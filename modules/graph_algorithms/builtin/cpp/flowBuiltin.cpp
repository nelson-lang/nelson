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
#include "flowBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
//=============================================================================
//   [value, flow, sourceSide] = nelson.graph_algorithms.internal.flow('max', n, s, t, directed,
//   capacity, source, sink) [value, cost, flow] = nelson.graph_algorithms.internal.flow('mincost',
//   n, s, t, directed, capacity, cost, source, sink, amount)
// Nodes are 1-based; flow has one value per edge; sourceSide is logical.
//=============================================================================
static ArrayOf
doubleColumn(const std::vector<double>& values)
{
    ArrayOf out = ArrayOf::doubleMatrix2d(static_cast<indexType>(values.size()), 1);
    auto* data = static_cast<double*>(out.readWriteDataPointer());
    for (size_t k = 0; k < values.size(); ++k) {
        data[k] = values[k];
    }
    return out;
}
//=============================================================================
static index_t
nodeArgument(const ArrayOf& value, index_t n)
{
    double v = value.asDoubleScalar();
    if (!(v >= 1) || v > static_cast<double>(n)
        || v != static_cast<double>(static_cast<index_t>(v))) {
        Error(L"Nelson:graph_algorithms:invalidNodeID", L"Invalid node index.");
    }
    return static_cast<index_t>(v) - 1;
}
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::flowBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 8, 10);
    nargoutcheck(nLhs, 0, 3);
    const std::wstring op = argIn[0].asWideString();
    Graph graph = graphFromArguments(argIn, 1);
    const index_t n = graph.numNodes();
    ArrayOfVector retval;
    try {
        if (op == L"max") {
            nargincheck(argIn, 8, 8);
            std::vector<double> capacity = toWeights(argIn[5], graph.numEdges());
            MaxFlowResult r
                = maxFlow(graph, capacity, nodeArgument(argIn[6], n), nodeArgument(argIn[7], n));
            retval << ArrayOf::doubleScalar(r.value);
            retval << doubleColumn(r.flow);
            Dimensions dims(static_cast<indexType>(n), 1);
            logical* data = static_cast<logical*>(
                ArrayOf::allocateArrayOf(NLS_LOGICAL, dims.elementCount(), stringVector(), true));
            for (index_t k = 0; k < n; ++k) {
                data[k] = r.sourceSide[k] ? 1 : 0;
            }
            retval << ArrayOf(NLS_LOGICAL, dims, data);
            return retval;
        }
        if (op == L"mincost") {
            nargincheck(argIn, 10, 10);
            std::vector<double> capacity = toWeights(argIn[5], graph.numEdges());
            std::vector<double> cost = toWeights(argIn[6], graph.numEdges());
            double amount = argIn[9].asDoubleScalar();
            MinCostFlowResult r = minCostFlow(graph, capacity, cost, nodeArgument(argIn[7], n),
                nodeArgument(argIn[8], n), amount);
            retval << ArrayOf::doubleScalar(r.value);
            retval << ArrayOf::doubleScalar(r.cost);
            retval << doubleColumn(r.flow);
            return retval;
        }
    } catch (const GraphAlgorithmError& e) {
        raiseGraphAlgorithmError(e);
    }
    Error(L"Nelson:graph_algorithms:invalidQuery", L"Unknown graph query.");
    return retval;
}
//=============================================================================
