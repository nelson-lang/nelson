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
// Queries on the internal graph core. Graph given as (n, s, t, directed), 1-based; the
// successors, predecessors, neighbors, ismultigraph and degree queries also take the m x 2
// end nodes matrix as s with t = [].
//   ids = query('successors', n, s, t, directed, node)
//   ids = query('predecessors', n, s, t, directed, node)
//   ids = query('neighbors', n, s, t, directed, node)   % union, sorted
//   idx = query('findedge', n, s, t, directed, u, v)   % first edge, 0 if none
//   [idx, k] = query('findedges', n, s, t, directed, u, v)   % all edges, pair index
//   tf = query('ismultigraph', n, s, t, directed)
//   [outdeg, indeg] = query('degree', n, s, t, directed)
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::queryBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 5, 7);
    nargoutcheck(nLhs, 0, 2);
    const std::wstring op = argIn[0].asWideString();
    ArrayOfVector retval;
    if (op == L"successors" || op == L"predecessors" || op == L"neighbors" || op == L"degree"
        || op == L"ismultigraph") {
        // a scan of the end nodes, without building the adjacency of the graph
        const index_t nbNodes = toCount(argIn[1], L"n");
        ArrayOf ends(argIn[2]);
        ArrayOf targets(argIn[3]);
        ends.promoteType(NLS_DOUBLE);
        targets.promoteType(NLS_DOUBLE);
        const double* ps = static_cast<const double*>(ends.dataPointer());
        const double* pt = nullptr;
        indexType m = 0;
        if (targets.isEmpty() && ends.columns() == 2) {
            // the m x 2 end nodes matrix of the graph
            m = ends.rows();
            pt = ps + m;
        } else {
            if (ends.elementCount() != targets.elementCount()) {
                Error(L"Nelson:graph_algorithms:endNodesSizeMismatch",
                    L"Source and target node vectors must have the same number of elements.");
            }
            m = ends.elementCount();
            pt = static_cast<const double*>(targets.dataPointer());
        }
        const bool directed = argIn[4].asLogicalScalar();
        if (op == L"degree") {
            const double limit = static_cast<double>(nbNodes);
            for (indexType k = 0; k < m; ++k) {
                if (!(ps[k] >= 1 && ps[k] <= limit && pt[k] >= 1 && pt[k] <= limit)) {
                    Error(L"Nelson:graph_algorithms:nodeOutOfRange",
                        L"Node indices must not exceed the number of nodes.");
                }
            }
            std::vector<index_t> out(nbNodes, 0);
            std::vector<index_t> in(directed ? nbNodes : 0, 0);
            for (indexType k = 0; k < m; ++k) {
                const index_t a = static_cast<index_t>(ps[k]) - 1;
                const index_t b = static_cast<index_t>(pt[k]) - 1;
                out[a]++;
                if (directed) {
                    in[b]++;
                } else {
                    out[b]++;
                }
            }
            retval << toDoubleColumn(out, 0);
            if (nLhs > 1) {
                retval << toDoubleColumn(directed ? in : out, 0);
            }
            return retval;
        }
        if (op == L"ismultigraph") {
            // the end nodes of a graph are sorted: equal pairs are neighbours
            bool sorted = true;
            bool repeated = false;
            for (indexType k = 1; k < m && sorted; ++k) {
                sorted = ps[k - 1] < ps[k] || (ps[k - 1] == ps[k] && pt[k - 1] <= pt[k]);
                repeated = repeated || (ps[k - 1] == ps[k] && pt[k - 1] == pt[k]);
            }
            if (!directed) {
                for (indexType k = 0; k < m && sorted; ++k) {
                    sorted = ps[k] <= pt[k];
                }
            }
            if (!sorted) {
                Graph graph = graphFromArguments(argIn, 1);
                repeated = graph.isMultigraph();
            }
            retval << ArrayOf::logicalScalar(repeated);
            return retval;
        }
        nargincheck(argIn, 6, 6);
        std::vector<index_t> nodes = toZeroBasedIndices(argIn[5], L"node");
        if (nodes.size() != 1 || nodes[0] >= nbNodes) {
            Error(L"Nelson:graph_algorithms:invalidNode", L"Invalid node index.");
        }
        const double node = static_cast<double>(nodes[0] + 1);
        const bool outgoing = op != L"predecessors";
        const bool incoming = op != L"successors" || !directed;
        std::vector<index_t> result;
        for (indexType k = 0; k < m; ++k) {
            if (outgoing && ps[k] == node) {
                result.push_back(static_cast<index_t>(pt[k]) - 1);
            }
            if (incoming && pt[k] == node) {
                result.push_back(static_cast<index_t>(ps[k]) - 1);
            }
        }
        std::sort(result.begin(), result.end());
        result.erase(std::unique(result.begin(), result.end()), result.end());
        retval << toDoubleColumn(result, 1);
        return retval;
    }
    Graph graph = graphFromArguments(argIn, 1);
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
    Error(L"Nelson:graph_algorithms:invalidQuery", L"Unknown graph query.");
    return retval;
}
//=============================================================================
