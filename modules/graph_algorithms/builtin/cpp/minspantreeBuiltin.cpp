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
#include "minspantreeBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
//=============================================================================
// [edges, pred] = nelson.graph_algorithms.internal.minspantree(n, s, t, weights, root, prim,
// forest) edges: ascending 1-based edge indices of the tree; pred: 1-by-n parents, 0 for roots, NaN
// for nodes outside the tree.
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::minspantreeBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 7, 7);
    nargoutcheck(nLhs, 0, 2);
    const index_t nbNodes = toCount(argIn[0], L"n");
    std::vector<index_t> s = toZeroBasedIndices(argIn[1], L"s");
    std::vector<index_t> t = toZeroBasedIndices(argIn[2], L"t");
    if (s.size() != t.size()) {
        Error(L"Nelson:graph_algorithms:endNodesSizeMismatch",
            L"Source and target node vectors must have the same number of elements.");
    }
    for (size_t k = 0; k < s.size(); ++k) {
        if (s[k] >= nbNodes || t[k] >= nbNodes) {
            Error(L"Nelson:graph_algorithms:nodeOutOfRange",
                L"Node indices must not exceed the number of nodes.");
        }
    }
    Graph graph(nbNodes, s, t, false);
    std::vector<double> weights = toWeights(argIn[3], graph.numEdges());
    std::vector<index_t> root = toZeroBasedIndices(argIn[4], L"root");
    if (root.size() != 1 || root[0] >= nbNodes) {
        Error(L"Nelson:graph_algorithms:invalidNode", L"Invalid node index.");
    }
    SpanningForest tree = minimumSpanningTree(
        graph, weights, root[0], argIn[5].asLogicalScalar(), argIn[6].asLogicalScalar());
    ArrayOfVector retval;
    retval << toDoubleColumn(tree.edges, 1);
    if (nLhs > 1) {
        ArrayOf pred = ArrayOf::doubleMatrix2d(1, static_cast<indexType>(nbNodes));
        auto* data = static_cast<double*>(pred.readWriteDataPointer());
        for (index_t v = 0; v < nbNodes; ++v) {
            if (!tree.inTree[v]) {
                data[v] = std::numeric_limits<double>::quiet_NaN();
            } else {
                data[v]
                    = tree.parent[v] == invalidIndex ? 0 : static_cast<double>(tree.parent[v]) + 1;
            }
        }
        retval << pred;
    }
    return retval;
}
//=============================================================================
