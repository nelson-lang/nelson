//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include <limits>
#include "searchBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
//=============================================================================
// [event, node, from, to, edge] = nelson.graph_algorithms.internal.search(n, s, t, directed, start,
// depthFirst, mask, restart) One row per recorded event; event codes 0..5 (startnode, discovernode,
// finishnode, edgetonew, edgetodiscovered, edgetofinished); 1-based indices, NaN where not
// applicable.
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::searchBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 8, 8);
    nargoutcheck(nLhs, 0, 5);
    Graph graph = graphFromArguments(argIn, 0);
    std::vector<index_t> start = toZeroBasedIndices(argIn[4], L"start");
    if (start.size() != 1 || start[0] >= graph.numNodes()) {
        Error(L"Nelson:graph_algorithms:invalidNode", L"Invalid node index.");
    }
    const bool depthFirst = argIn[5].asLogicalScalar();
    const unsigned mask = static_cast<unsigned>(argIn[6].asDoubleScalar());
    const bool restart = argIn[7].asLogicalScalar();
    std::vector<SearchRecord> records = graphSearch(graph, start[0], depthFirst, mask, restart);
    const indexType nbRows = static_cast<indexType>(records.size());
    const double nan = std::numeric_limits<double>::quiet_NaN();
    auto oneBased = [&](index_t v) { return v == invalidIndex ? nan : static_cast<double>(v) + 1; };
    ArrayOfVector retval;
    ArrayOf columns[5];
    double* data[5];
    for (int c = 0; c < 5; ++c) {
        columns[c] = ArrayOf::doubleMatrix2d(nbRows, 1);
        data[c] = static_cast<double*>(columns[c].readWriteDataPointer());
    }
    for (indexType k = 0; k < nbRows; ++k) {
        const SearchRecord& r = records[k];
        data[0][k] = static_cast<double>(static_cast<int>(r.event));
        data[1][k] = oneBased(r.node);
        data[2][k] = oneBased(r.from);
        data[3][k] = oneBased(r.to);
        data[4][k] = oneBased(r.edge);
    }
    for (int c = 0; c < 5; ++c) {
        retval << columns[c];
    }
    return retval;
}
//=============================================================================
