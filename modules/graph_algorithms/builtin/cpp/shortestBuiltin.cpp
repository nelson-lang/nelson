//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <limits>
#include "shortestBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
//=============================================================================
// [D, P, E] = nelson.graph_algorithms.internal.shortest(n, s, t, directed, weights, method, sources, reverse)
// Row k holds the single-source result of sources(k): D distances (Inf when
// unreachable), P previous node (next node when reverse), E edge to it; 0 when
// none. method: 'unweighted', 'positive', 'mixed' or 'acyclic'.
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::shortestBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 8, 8);
    nargoutcheck(nLhs, 0, 3);
    Graph graph = graphFromArguments(argIn, 0);
    std::vector<double> weights = toWeights(argIn[4], graph.numEdges());
    const std::wstring name = argIn[5].asWideString();
    PathMethod method = PathMethod::Unweighted;
    if (name == L"positive") {
        method = PathMethod::Positive;
    } else if (name == L"mixed") {
        method = PathMethod::Mixed;
    } else if (name == L"acyclic") {
        method = PathMethod::Acyclic;
    } else if (name != L"unweighted") {
        Error(L"Nelson:graph_algorithms:invalidMethod", L"Unknown shortest path method.");
    }
    if (method != PathMethod::Unweighted && weights.empty()) {
        weights.assign(graph.numEdges(), 1.0);
    }
    std::vector<index_t> sources = toZeroBasedIndices(argIn[6], L"sources");
    for (index_t v : sources) {
        if (v >= graph.numNodes()) {
            Error(L"Nelson:graph_algorithms:invalidNode", L"Invalid node index.");
        }
    }
    const bool reverse = argIn[7].asLogicalScalar();
    const indexType rows = static_cast<indexType>(sources.size());
    const indexType n = static_cast<indexType>(graph.numNodes());
    ArrayOf D = ArrayOf::doubleMatrix2d(rows, n);
    ArrayOf P = ArrayOf::doubleMatrix2d(nLhs > 1 ? rows : 0, nLhs > 1 ? n : 0);
    ArrayOf E = ArrayOf::doubleMatrix2d(nLhs > 2 ? rows : 0, nLhs > 2 ? n : 0);
    auto* d = static_cast<double*>(D.readWriteDataPointer());
    auto* p = static_cast<double*>(P.readWriteDataPointer());
    auto* e = static_cast<double*>(E.readWriteDataPointer());
    try {
        for (indexType r = 0; r < rows; ++r) {
            ShortestPathTree tree = shortestPaths(graph, weights, sources[r], method, reverse);
            for (indexType v = 0; v < n; ++v) {
                d[r + v * rows] = tree.distance[v];
                if (nLhs > 1) {
                    p[r + v * rows] = tree.parent[v] == invalidIndex
                        ? 0
                        : static_cast<double>(tree.parent[v]) + 1;
                }
                if (nLhs > 2) {
                    e[r + v * rows] = tree.parentEdge[v] == invalidIndex
                        ? 0
                        : static_cast<double>(tree.parentEdge[v]) + 1;
                }
            }
        }
    } catch (const GraphAlgorithmError& ex) {
        raiseGraphAlgorithmError(ex);
    }
    ArrayOfVector retval;
    retval << D;
    if (nLhs > 1) {
        retval << P;
    }
    if (nLhs > 2) {
        retval << E;
    }
    return retval;
}
//=============================================================================
