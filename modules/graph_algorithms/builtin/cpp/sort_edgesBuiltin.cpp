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
#include <vector>
#include "sort_edgesBuiltin.hpp"
#include "GraphEdgeSort.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
using namespace Nelson;
//=============================================================================
static std::vector<size_t>
toNodeIndices(const ArrayOf& value, const std::wstring& name)
{
    if (!(value.isNumeric() && value.isReal() && !value.isSparse())
        || !(value.isVector() || value.isEmpty())) {
        Error(L"Nelson:graph_algorithms:invalidEndNodes",
            L"%s must be a real numeric vector of positive integers.", name.c_str());
    }
    std::vector<double> values = value.asDoubleVector();
    std::vector<size_t> nodes(values.size());
    for (size_t k = 0; k < values.size(); ++k) {
        const double v = values[k];
        if (!std::isfinite(v) || v < 1 || v != std::floor(v)) {
            Error(L"Nelson:graph_algorithms:invalidEndNodes",
                L"%s must be a real numeric vector of positive integers.", name.c_str());
        }
        nodes[k] = static_cast<size_t>(v);
    }
    return nodes;
}
//=============================================================================
static ArrayOf
toDoubleColumn(const std::vector<size_t>& values, size_t offset)
{
    const indexType nbElements = static_cast<indexType>(values.size());
    ArrayOf out = ArrayOf::doubleMatrix2d(nbElements, 1);
    auto* data = static_cast<double*>(out.readWriteDataPointer());
    for (indexType k = 0; k < nbElements; ++k) {
        data[k] = static_cast<double>(values[k] + offset);
    }
    return out;
}
//=============================================================================
// [s, t, idx] = nelson.graph_algorithms.internal.sort_edges(s, t, directed)
//=============================================================================
ArrayOfVector
Nelson::GraphAlgorithmsGateway::sort_edgesBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 3, 3);
    nargoutcheck(nLhs, 0, 3);
    std::vector<size_t> source = toNodeIndices(argIn[0], L"s");
    std::vector<size_t> target = toNodeIndices(argIn[1], L"t");
    if (source.size() != target.size()) {
        Error(L"Nelson:graph_algorithms:endNodesSizeMismatch",
            L"Source and target node vectors must have the same number of elements.");
    }
    const bool directed = argIn[2].asLogicalScalar();
    std::vector<size_t> permutation;
    GraphAlgorithms::sortEdges(source, target, directed, permutation);
    ArrayOfVector retval;
    retval << toDoubleColumn(source, 0);
    if (nLhs > 1) {
        retval << toDoubleColumn(target, 0);
    }
    if (nLhs > 2) {
        retval << toDoubleColumn(permutation, 1);
    }
    return retval;
}
//=============================================================================
