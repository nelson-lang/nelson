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
#include "sparse_patternBuiltin.hpp"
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
//   M = nelson.graph_algorithms.internal.sparse_pattern('matchpairs', C, costUnmatched, maximize)
//   p = nelson.graph_algorithms.internal.sparse_pattern('matching', m, n, i, j)
//   [p, q, r, s, cc, rr] = nelson.graph_algorithms.internal.sparse_pattern('dmperm', m, n, i, j)
//   [parent, post] = nelson.graph_algorithms.internal.sparse_pattern('etree', m, n, i, j,
//   columnTree) [x, y, h, s] = nelson.graph_algorithms.internal.sparse_pattern('treelayout',
//   parent, post)
// i, j: 1-based row and column indices of the nonzeros. Outputs are 1-based rows.
//=============================================================================
static SparsePattern
patternFromArguments(const ArrayOfVector& argIn)
{
    SparsePattern A;
    A.rows = toCount(argIn[1], L"m");
    A.cols = toCount(argIn[2], L"n");
    std::vector<index_t> i = toZeroBasedIndices(argIn[3], L"i");
    std::vector<index_t> j = toZeroBasedIndices(argIn[4], L"j");
    if (i.size() != j.size()) {
        Error(L"Nelson:graph_algorithms:endNodesSizeMismatch",
            L"Source and target node vectors must have the same number of elements.");
    }
    std::vector<std::pair<index_t, index_t>> entries;
    entries.reserve(i.size());
    for (size_t k = 0; k < i.size(); ++k) {
        if (i[k] >= A.rows || j[k] >= A.cols) {
            Error(L"Nelson:graph_algorithms:nodeOutOfRange",
                L"Node indices must not exceed the number of nodes.");
        }
        entries.push_back({ j[k], i[k] });
    }
    std::sort(entries.begin(), entries.end());
    entries.erase(std::unique(entries.begin(), entries.end()), entries.end());
    A.colPtr.assign(A.cols + 1, 0);
    A.rowInd.reserve(entries.size());
    for (const auto& e : entries) {
        ++A.colPtr[e.first + 1];
        A.rowInd.push_back(e.second);
    }
    for (index_t c = 0; c < A.cols; ++c) {
        A.colPtr[c + 1] += A.colPtr[c];
    }
    return A;
}
//=============================================================================
static std::vector<index_t>
toParents(const ArrayOf& value)
{
    std::vector<double> v = value.asDoubleVector();
    std::vector<index_t> parent(v.size());
    for (size_t k = 0; k < v.size(); ++k) {
        if (!(v[k] >= 0) || v[k] > static_cast<double>(v.size()) || v[k] != std::floor(v[k])) {
            Error(L"Nelson:graph_algorithms:invalidParent",
                L"parent must be a real numeric vector of nonnegative integers.");
        }
        parent[k] = v[k] == 0 ? invalidIndex : static_cast<index_t>(v[k]) - 1;
    }
    return parent;
}
//=============================================================================
static ArrayOf
boundaries(const index_t* values, size_t count)
{
    ArrayOf out = ArrayOf::doubleMatrix2d(1, static_cast<indexType>(count));
    auto* data = static_cast<double*>(out.readWriteDataPointer());
    for (size_t k = 0; k < count; ++k) {
        data[k] = static_cast<double>(values[k]) + 1;
    }
    return out;
}
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::sparse_patternBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 6);
    nargoutcheck(nLhs, 0, 6);
    const std::wstring op = argIn[0].asWideString();
    ArrayOfVector retval;
    if (op == L"matchpairs") {
        nargincheck(argIn, 4, 4);
        ArrayOf C = argIn[1];
        if (!(C.isNumeric() && C.isReal()) || C.isSparse() || !C.is2D()) {
            Error(L"Nelson:graph_algorithms:invalidCost", L"Cost must be a real numeric matrix.");
        }
        index_t m = C.dimensions().rows();
        index_t n = C.dimensions().columns();
        std::vector<double> cost = C.asDoubleVector();
        auto pairs = matchPairs(cost, m, n, argIn[2].asDoubleScalar(), argIn[3].asLogicalScalar());
        ArrayOf M = ArrayOf::doubleMatrix2d(static_cast<indexType>(pairs.size()), 2);
        auto* data = static_cast<double*>(M.readWriteDataPointer());
        for (size_t k = 0; k < pairs.size(); ++k) {
            data[k] = static_cast<double>(pairs[k].first) + 1;
            data[k + pairs.size()] = static_cast<double>(pairs[k].second) + 1;
        }
        retval << M;
        return retval;
    }
    if (op == L"treelayout") {
        nargincheck(argIn, 3, 3);
        std::vector<index_t> parent = toParents(argIn[1]);
        std::vector<index_t> post;
        if (argIn[2].isEmpty()) {
            post = treePostorder(parent);
        } else {
            post = toZeroBasedIndices(argIn[2], L"post");
        }
        if (post.size() != parent.size()) {
            Error(L"Nelson:graph_algorithms:invalidPostorder",
                L"The postorder must be a permutation of the nodes.");
        }
        TreeLayout layout = treeLayout(parent, post);
        retval << doubleArray(layout.x, true);
        retval << doubleArray(layout.y, true);
        retval << ArrayOf::doubleScalar(static_cast<double>(layout.height));
        retval << ArrayOf::doubleScalar(static_cast<double>(layout.separator));
        return retval;
    }
    nargincheck(argIn, 5, 6);
    SparsePattern A = patternFromArguments(argIn);
    if (op == L"matching") {
        retval << indexArray(maximumMatching(A), true);
        return retval;
    }
    if (op == L"dmperm") {
        DulmageMendelsohn dm = dulmageMendelsohn(A);
        retval << indexArray(dm.p, true);
        retval << indexArray(dm.q, true);
        retval << boundaries(dm.r.data(), dm.r.size());
        retval << boundaries(dm.s.data(), dm.s.size());
        retval << boundaries(dm.cc, 5);
        retval << boundaries(dm.rr, 5);
        return retval;
    }
    if (op == L"etree") {
        nargincheck(argIn, 6, 6);
        std::vector<index_t> parent = eliminationTree(A, argIn[5].asLogicalScalar());
        retval << indexArray(parent, true);
        if (nLhs > 1) {
            retval << indexArray(treePostorder(parent), true);
        }
        return retval;
    }
    Error(L"Nelson:graph_algorithms:invalidQuery", L"Unknown graph query.");
    return retval;
}
//=============================================================================
