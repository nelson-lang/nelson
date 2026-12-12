//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "componentsBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
//=============================================================================
//   [bins, count] = nelson.graph_algorithms.internal.components('weak' | 'strong', n, s, t,
//   directed) tf = nelson.graph_algorithms.internal.components('isdag' | 'hascycles', n, s, t,
//   directed) order = nelson.graph_algorithms.internal.components('toposort', n, s, t, directed,
//   stable) ST = nelson.graph_algorithms.internal.components('transclosure' | 'transreduction', n,
//   s, t, directed) [bins, ST] = nelson.graph_algorithms.internal.components('condensation', n, s,
//   t, directed) [edges, exists] = nelson.graph_algorithms.internal.components('euler', n, s, t,
//   directed, closed)
// Indices are 1-based.
//=============================================================================
static ArrayOf
pairsToMatrix(const std::vector<std::pair<index_t, index_t>>& pairs)
{
    const indexType m = static_cast<indexType>(pairs.size());
    ArrayOf out = ArrayOf::doubleMatrix2d(m, 2);
    auto* data = static_cast<double*>(out.readWriteDataPointer());
    for (indexType k = 0; k < m; ++k) {
        data[k] = static_cast<double>(pairs[k].first) + 1;
        data[k + m] = static_cast<double>(pairs[k].second) + 1;
    }
    return out;
}
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::componentsBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 5, 6);
    nargoutcheck(nLhs, 0, 2);
    const std::wstring op = argIn[0].asWideString();
    Graph graph = graphFromArguments(argIn, 1);
    ArrayOfVector retval;
    try {
        if (op == L"weak" || op == L"strong") {
            index_t count = 0;
            std::vector<index_t> bins
                = (op == L"weak") ? weakComponents(graph, count) : strongComponents(graph, count);
            retval << toDoubleColumn(bins, 1);
            if (nLhs > 1) {
                retval << ArrayOf::doubleScalar(static_cast<double>(count));
            }
            return retval;
        }
        if (op == L"isdag") {
            retval << ArrayOf::logicalScalar(graph.isDirected() && isAcyclic(graph));
            return retval;
        }
        if (op == L"hascycles") {
            retval << ArrayOf::logicalScalar(hasCycles(graph));
            return retval;
        }
        if (op == L"toposort") {
            nargincheck(argIn, 6, 6);
            retval << toDoubleColumn(topologicalSort(graph, argIn[5].asLogicalScalar()), 1);
            return retval;
        }
        if (op == L"transclosure") {
            retval << pairsToMatrix(transitiveClosure(graph));
            return retval;
        }
        if (op == L"transreduction") {
            retval << pairsToMatrix(transitiveReduction(graph));
            return retval;
        }
        if (op == L"condensation") {
            index_t count = 0;
            std::vector<index_t> bins = strongComponents(graph, count);
            retval << toDoubleColumn(bins, 1);
            retval << pairsToMatrix(condensationEdges(graph, bins));
            return retval;
        }
        if (op == L"euler") {
            nargincheck(argIn, 6, 6);
            bool exists = false;
            std::vector<index_t> edges = eulerTrail(graph, argIn[5].asLogicalScalar(), exists);
            retval << toDoubleColumn(edges, 1);
            retval << ArrayOf::logicalScalar(exists);
            return retval;
        }
    } catch (const GraphAlgorithmError& e) {
        raiseGraphAlgorithmError(e);
    }
    Error(L"Nelson:graph_algorithms:invalidQuery", L"Unknown graph query.");
    return retval;
}
//=============================================================================
