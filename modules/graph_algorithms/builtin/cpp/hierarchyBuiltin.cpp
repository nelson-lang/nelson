//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <stdexcept>
#include "hierarchyBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
//=============================================================================
// Hierarchy (forest) queries of the internal graph core. parent is 1-based, 0 for a root.
//   d = nelson.graph_algorithms.internal.hierarchy('depth', parent)
//   a = nelson.graph_algorithms.internal.hierarchy('ancestors', parent, v)
//   c = nelson.graph_algorithms.internal.hierarchy('lca', parent, a, b)       % 0 when none
//   tf = nelson.graph_algorithms.internal.hierarchy('isancestor', parent, a, v)
//=============================================================================
static std::vector<index_t>
parentVector(const ArrayOf& value)
{
    if (!(value.isNumeric() && value.isReal() && !value.isSparse())) {
        Error(L"Nelson:graph_algorithms:invalidParent",
            L"parent must be a real numeric vector of nonnegative integers.");
    }
    std::vector<double> values = value.asDoubleVector();
    std::vector<index_t> parent(values.size());
    for (size_t k = 0; k < values.size(); ++k) {
        const double v = values[k];
        if (!(v >= 0) || v != static_cast<double>(static_cast<index_t>(v))) {
            Error(L"Nelson:graph_algorithms:invalidParent",
                L"parent must be a real numeric vector of nonnegative integers.");
        }
        parent[k] = (v == 0) ? invalidIndex : static_cast<index_t>(v) - 1;
    }
    return parent;
}
//=============================================================================
static index_t
oneNode(const ArrayOf& value, index_t n)
{
    std::vector<index_t> v = Nelson::GraphAlgorithmsGateway::toZeroBasedIndices(value, L"node");
    if (v.size() != 1 || v[0] >= n) {
        Error(L"Nelson:graph_algorithms:invalidNode", L"Invalid node index.");
    }
    return v[0];
}
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::hierarchyBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 2, 4);
    nargoutcheck(nLhs, 0, 1);
    const std::wstring op = argIn[0].asWideString();
    std::vector<index_t> parent = parentVector(argIn[1]);
    ArrayOfVector retval;
    try {
        Hierarchy h(parent);
        const index_t n = h.size();
        if (op == L"depth") {
            std::vector<index_t> d(n);
            for (index_t v = 0; v < n; ++v) {
                d[v] = h.depth(v);
            }
            retval << toDoubleColumn(d, 0);
        } else if (op == L"ancestors") {
            nargincheck(argIn, 3, 3);
            retval << toDoubleColumn(h.ancestors(oneNode(argIn[2], n)), 1);
        } else if (op == L"lca") {
            nargincheck(argIn, 4, 4);
            index_t c = h.lowestCommonAncestor(oneNode(argIn[2], n), oneNode(argIn[3], n));
            retval << ArrayOf::doubleScalar(c == invalidIndex ? 0. : static_cast<double>(c) + 1);
        } else if (op == L"isancestor") {
            nargincheck(argIn, 4, 4);
            retval << ArrayOf::logicalScalar(
                h.isAncestor(oneNode(argIn[2], n), oneNode(argIn[3], n)));
        } else {
            Error(L"Nelson:graph_algorithms:invalidHierarchyQuery", L"Unknown hierarchy query.");
        }
    } catch (const std::invalid_argument&) {
        Error(L"Nelson:graph_algorithms:cyclicParent", L"parent must not contain a cycle.");
    } catch (const std::out_of_range&) {
        Error(L"Nelson:graph_algorithms:invalidParent",
            L"parent must be a real numeric vector of nonnegative integers.");
    }
    return retval;
}
//=============================================================================
