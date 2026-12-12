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
#include <stdexcept>
#include "layoutBuiltin.hpp"
#include "GraphBuiltinHelpers.hpp"
#include "GraphLayout.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
using namespace Nelson::GraphAlgorithms;
//=============================================================================
// Node layouts of the internal graph core.
//   [x, y, z, edgeCoords, method] = nelson.graph_algorithms.internal.layout(method, n, s, t,
//   directed, name, value, ...)
// method: 'auto', 'circle', 'force', 'force3', 'layered', 'subspace', 'subspace3'.
// Options (already validated by the .m callers, node indices 1-based):
//   'Center', 'Iterations', 'WeightEffect', 'Weights', 'UseGravity',
//   'XStart', 'YStart', 'ZStart', 'Direction', 'Sources', 'Sinks', 'AssignLayers', 'Dimension'.
// edgeCoords is a numedges-by-1 cell; each cell holds the k-by-2 (or k-by-3) points of the edge.
//   tf = nelson.graph_algorithms.internal.layout('isacyclic', n, s, t, directed)
//=============================================================================
static std::vector<double>
doubleVector(const ArrayOf& value)
{
    if (value.isEmpty()) {
        return {};
    }
    return value.asDoubleVector();
}
//=============================================================================
static ArrayOf
toColumn(const std::vector<double>& values)
{
    double* data = static_cast<double*>(ArrayOf::allocateArrayOf(NLS_DOUBLE, values.size()));
    std::copy(values.begin(), values.end(), data);
    return ArrayOf(NLS_DOUBLE, Dimensions(values.size(), 1), data);
}
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::layoutBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 5);
    if ((argIn.size() - 5) % 2 != 0) {
        Error(L"Nelson:graph_algorithms:invalidLayoutOption",
            L"Layout options must be name-value pairs.");
    }
    nargoutcheck(nLhs, 0, 5);
    std::wstring method = argIn[0].asWideString();
    Graph graph = graphFromArguments(argIn, 1);
    const index_t n = graph.numNodes();
    ArrayOfVector retval;
    if (method == L"isacyclic") {
        retval << ArrayOf::logicalScalar(isAcyclic(graph));
        return retval;
    }
    index_t center = invalidIndex;
    ForceOptions force;
    LayeredOptions layered;
    index_t dimension = std::min<index_t>(100, n);
    for (size_t k = 5; k + 1 < argIn.size(); k += 2) {
        const std::wstring name = argIn[k].asWideString();
        const ArrayOf& value = argIn[k + 1];
        if (name == L"Center") {
            std::vector<index_t> c = toZeroBasedIndices(value, L"Center");
            center = c.empty() ? invalidIndex : c[0];
        } else if (name == L"Iterations") {
            force.iterations = toCount(value, L"Iterations");
        } else if (name == L"WeightEffect") {
            std::wstring w = value.asWideString();
            force.weightEffect = (w == L"direct")
                ? WeightEffect::Direct
                : ((w == L"inverse") ? WeightEffect::Inverse : WeightEffect::None);
        } else if (name == L"Weights") {
            force.weights = doubleVector(value);
        } else if (name == L"UseGravity") {
            force.useGravity = value.asLogicalScalar();
        } else if (name == L"XStart") {
            force.xStart = doubleVector(value);
        } else if (name == L"YStart") {
            force.yStart = doubleVector(value);
        } else if (name == L"ZStart") {
            force.zStart = doubleVector(value);
        } else if (name == L"Direction") {
            std::wstring d = value.asWideString();
            layered.direction = (d == L"up")
                ? LayerDirection::Up
                : ((d == L"left")
                          ? LayerDirection::Left
                          : ((d == L"right") ? LayerDirection::Right : LayerDirection::Down));
        } else if (name == L"Sources") {
            layered.sources = toZeroBasedIndices(value, L"Sources");
        } else if (name == L"Sinks") {
            layered.sinks = toZeroBasedIndices(value, L"Sinks");
        } else if (name == L"AssignLayers") {
            std::wstring a = value.asWideString();
            layered.assignment = (a == L"asap")
                ? LayerAssignment::Asap
                : ((a == L"alap") ? LayerAssignment::Alap : LayerAssignment::Auto);
        } else if (name == L"Dimension") {
            dimension = toCount(value, L"Dimension");
        } else {
            Error(L"Nelson:graph_algorithms:invalidLayoutOption", L"Invalid layout option: %s.",
                name.c_str());
        }
    }
    if (method == L"auto") {
        if (n > 100) {
            method = L"subspace";
        } else if (isAcyclic(graph)) {
            method = L"layered";
        } else {
            method = L"force";
        }
    }
    LayoutResult layout;
    int dims = 2;
    try {
        if (method == L"circle") {
            layout = circleLayout(graph, center);
        } else if (method == L"force" || method == L"force3") {
            dims = (method == L"force3") ? 3 : 2;
            force.dims = dims;
            layout = forceLayout(graph, force);
        } else if (method == L"layered") {
            layout = layeredLayout(graph, layered);
        } else if (method == L"subspace" || method == L"subspace3") {
            dims = (method == L"subspace3") ? 3 : 2;
            layout = subspaceLayout(graph, dims, dimension);
        } else {
            Error(L"Nelson:graph_algorithms:invalidLayoutMethod", L"Invalid layout method: %s.",
                method.c_str());
        }
    } catch (const std::out_of_range&) {
        Error(L"Nelson:graph_algorithms:invalidNode", L"Invalid node index.");
    }
    retval << toColumn(layout.x) << toColumn(layout.y) << toColumn(layout.z);
    const index_t m = graph.numEdges();
    ArrayOf* cells = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, m));
    for (index_t e = 0; e < m; ++e) {
        std::vector<Point3> path;
        if (e < layout.edgePaths.size() && !layout.edgePaths[e].empty()) {
            path = layout.edgePaths[e];
        } else {
            const index_t s = graph.edgeSource(e);
            const index_t t = graph.edgeTarget(e);
            path.push_back({ layout.x[s], layout.y[s], layout.z[s] });
            path.push_back({ layout.x[t], layout.y[t], layout.z[t] });
        }
        const indexType rows = path.size();
        double* data = static_cast<double*>(
            ArrayOf::allocateArrayOf(NLS_DOUBLE, rows * static_cast<indexType>(dims)));
        for (indexType r = 0; r < rows; ++r) {
            for (int d = 0; d < dims; ++d) {
                data[r + rows * d] = path[r][d];
            }
        }
        cells[e] = ArrayOf(NLS_DOUBLE, Dimensions(rows, dims), data);
    }
    retval << ArrayOf(NLS_CELL_ARRAY, Dimensions(m, 1), cells);
    retval << ArrayOf::characterArray(method);
    return retval;
}
//=============================================================================
