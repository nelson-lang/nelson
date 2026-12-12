//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "structureBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "GraphBuiltinArrays.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
using namespace Nelson::GraphAlgorithmsGateway;
//=============================================================================
//   [bins, cuts, count] = nelson.graph_algorithms.internal.structure('biconncomp', n, s, t, false)
//   [cycles, edgecycles] = nelson.graph_algorithms.internal.structure('cyclebasis', n, s, t, false)
//   [paths, edgepaths] = nelson.graph_algorithms.internal.structure('allpaths', n, s, t, directed,
//   source, target, maxCount, maxLength, minLength) [cycles, edgecycles] =
//   nelson.graph_algorithms.internal.structure('allcycles', n, s, t, directed, maxCount, maxLength,
//   minLength) C = nelson.graph_algorithms.internal.structure('closeness', n, s, t, directed, cost,
//   incoming) C = nelson.graph_algorithms.internal.structure('betweenness', n, s, t, directed,
//   cost) C = nelson.graph_algorithms.internal.structure('pagerank' | 'eigenvector' | 'hubs' |
//   'authorities', n, s, t, directed, weights, followProbability, tolerance, maxIterations) [P,
//   edgeMap] = nelson.graph_algorithms.internal.structure('isomorphism', n, s, t, directed, n2, s2,
//   t2, nodeLabels1, nodeLabels2, edgeLabels1, edgeLabels2)
// Nodes and edges are 1-based; bins is 0 for self-loops; P is [] without isomorphism.
//=============================================================================
static std::vector<index_t>
toLabels(const ArrayOf& value)
{
    std::vector<index_t> labels;
    if (value.isEmpty()) {
        return labels;
    }
    std::vector<double> v = value.asDoubleVector();
    labels.reserve(v.size());
    for (double x : v) {
        labels.push_back(static_cast<index_t>(x));
    }
    return labels;
}
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::structureBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 5, 12);
    nargoutcheck(nLhs, 0, 3);
    const std::wstring op = argIn[0].asWideString();
    Graph graph = graphFromArguments(argIn, 1);
    ArrayOfVector retval;
    try {
        if (op == L"biconncomp") {
            BiconnectedComponents bc = biconnectedComponents(graph);
            retval << indexArray(bc.edgeBins, true);
            retval << indexArray(bc.cutVertices, true);
            retval << ArrayOf::doubleScalar(static_cast<double>(bc.count));
            return retval;
        }
        if (op == L"cyclebasis") {
            CycleList cycles = cycleBasis(graph);
            retval << cellOfRows(cycles.nodes);
            retval << cellOfRows(cycles.edges);
            return retval;
        }
        if (op == L"allpaths") {
            nargincheck(argIn, 10, 10);
            index_t n = graph.numNodes();
            index_t source = toCount(argIn[5], L"source");
            index_t target = toCount(argIn[6], L"target");
            if (source < 1 || source > n || target < 1 || target > n) {
                Error(L"Nelson:graph_algorithms:invalidNodeID", L"Invalid node index.");
            }
            CycleList paths = allPaths(graph, source - 1, target - 1, toLimit(argIn[7]),
                toLimit(argIn[8]), toLimit(argIn[9]));
            retval << cellOfRows(paths.nodes);
            retval << cellOfRows(paths.edges);
            return retval;
        }
        if (op == L"allcycles") {
            nargincheck(argIn, 8, 8);
            CycleList cycles
                = allCycles(graph, toLimit(argIn[5]), toLimit(argIn[6]), toLimit(argIn[7]));
            retval << cellOfRows(cycles.nodes);
            retval << cellOfRows(cycles.edges);
            return retval;
        }
        if (op == L"closeness") {
            nargincheck(argIn, 7, 7);
            std::vector<double> cost = toWeights(argIn[5], graph.numEdges());
            retval << doubleArray(
                closenessCentrality(graph, cost, argIn[6].asLogicalScalar()), false);
            return retval;
        }
        if (op == L"betweenness") {
            nargincheck(argIn, 6, 6);
            std::vector<double> cost = toWeights(argIn[5], graph.numEdges());
            retval << doubleArray(betweennessCentrality(graph, cost), false);
            return retval;
        }
        if (op == L"pagerank" || op == L"eigenvector" || op == L"hubs" || op == L"authorities") {
            nargincheck(argIn, 9, 9);
            std::vector<double> weights = toWeights(argIn[5], graph.numEdges());
            SpectralKind kind = SpectralKind::PageRank;
            if (op == L"eigenvector") {
                kind = SpectralKind::Eigenvector;
            } else if (op == L"hubs") {
                kind = SpectralKind::Hubs;
            } else if (op == L"authorities") {
                kind = SpectralKind::Authorities;
            }
            retval << doubleArray(
                spectralCentrality(graph, weights, kind, argIn[6].asDoubleScalar(),
                    argIn[7].asDoubleScalar(), toLimit(argIn[8])),
                false);
            return retval;
        }
        if (op == L"isomorphism") {
            nargincheck(argIn, 12, 12);
            ArrayOfVector second;
            second << argIn[5] << argIn[6] << argIn[7] << argIn[4];
            Graph other = graphFromArguments(second, 0);
            std::vector<index_t> nodeMap, edgeMap;
            bool found = isomorphism(graph, other, toLabels(argIn[8]), toLabels(argIn[9]),
                toLabels(argIn[10]), toLabels(argIn[11]), nodeMap, edgeMap);
            if (!found) {
                retval << ArrayOf::doubleMatrix2d(0, 0);
                retval << ArrayOf::doubleMatrix2d(0, 0);
            } else {
                retval << indexArray(nodeMap, false);
                retval << indexArray(edgeMap, false);
            }
            return retval;
        }
    } catch (const GraphAlgorithmError& e) {
        raiseGraphAlgorithmError(e);
    }
    Error(L"Nelson:graph_algorithms:invalidQuery", L"Unknown graph query.");
    return retval;
}
//=============================================================================
