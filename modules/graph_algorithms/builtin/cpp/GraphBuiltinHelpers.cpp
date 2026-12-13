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
#include <stdexcept>
#include "GraphBuiltinHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson::GraphAlgorithmsGateway {
//=============================================================================
std::vector<GraphAlgorithms::index_t>
toZeroBasedIndices(const ArrayOf& value, const std::wstring& name)
{
    if (!(value.isNumeric() && value.isReal() && !value.isSparse())
        || !(value.isVector() || value.isEmpty() || value.isScalar())) {
        Error(L"Nelson:graph_algorithms:invalidEndNodes",
            L"%s must be a real numeric vector of positive integers.", name.c_str());
    }
    ArrayOf asDouble(value);
    if (!asDouble.isDoubleClass()) {
        asDouble.promoteType(NLS_DOUBLE);
    }
    const double* values = static_cast<const double*>(asDouble.dataPointer());
    const size_t count = static_cast<size_t>(asDouble.elementCount());
    std::vector<GraphAlgorithms::index_t> nodes(count);
    for (size_t k = 0; k < count; ++k) {
        const double v = values[k];
        if (!std::isfinite(v) || v < 1 || v != std::floor(v)) {
            Error(L"Nelson:graph_algorithms:invalidEndNodes",
                L"%s must be a real numeric vector of positive integers.", name.c_str());
        }
        nodes[k] = static_cast<GraphAlgorithms::index_t>(v) - 1;
    }
    return nodes;
}
//=============================================================================
GraphAlgorithms::index_t
toCount(const ArrayOf& value, const std::wstring& name)
{
    if (!(value.isNumeric() && value.isReal() && value.isScalar())) {
        Error(L"Nelson:graph_algorithms:invalidCount", L"%s must be a nonnegative integer scalar.",
            name.c_str());
    }
    const double v = value.asDoubleScalar();
    if (!std::isfinite(v) || v < 0 || v != std::floor(v)) {
        Error(L"Nelson:graph_algorithms:invalidCount", L"%s must be a nonnegative integer scalar.",
            name.c_str());
    }
    return static_cast<GraphAlgorithms::index_t>(v);
}
//=============================================================================
ArrayOf
toDoubleColumn(const std::vector<GraphAlgorithms::index_t>& values, double offset)
{
    const indexType nbElements = static_cast<indexType>(values.size());
    ArrayOf out = ArrayOf::doubleMatrix2d(nbElements, 1);
    auto* data = static_cast<double*>(out.readWriteDataPointer());
    for (indexType k = 0; k < nbElements; ++k) {
        data[k] = static_cast<double>(values[k]) + offset;
    }
    return out;
}
//=============================================================================
std::vector<double>
toWeights(const ArrayOf& value, GraphAlgorithms::index_t nbEdges)
{
    if (value.isEmpty()) {
        return {};
    }
    if (!(value.isNumeric() && value.isReal() && !value.isSparse())
        || value.elementCount() != nbEdges) {
        Error(L"Nelson:graph_algorithms:invalidWeights",
            L"Edge weights must be a real numeric vector with one value per edge.");
    }
    std::vector<double> w = value.asDoubleVector();
    for (double v : w) {
        if (std::isnan(v)) {
            Error(L"Nelson:graph_algorithms:invalidWeights",
                L"Edge weights must be a real numeric vector with one value per edge.");
        }
    }
    return w;
}
//=============================================================================
void
raiseGraphAlgorithmError(const GraphAlgorithms::GraphAlgorithmError& e)
{
    using Kind = GraphAlgorithms::GraphAlgorithmError::Kind;
    switch (e.kind()) {
    case Kind::NegativeCycle:
        Error(L"Nelson:graph_algorithms:negativeCycle",
            L"The graph has a negative cycle: shortest paths are not defined.");
        break;
    case Kind::NotAcyclic:
        Error(
            L"Nelson:graph_algorithms:notAcyclic", L"The graph must be a directed acyclic graph.");
        break;
    case Kind::NegativeWeight:
        Error(L"Nelson:graph_algorithms:negativeWeights",
            L"Method 'positive' requires nonnegative edge weights.");
        break;
    default:
        Error(L"Nelson:graph_algorithms:invalidWeights",
            L"Edge weights must be a real numeric vector with one value per edge.");
        break;
    }
    throw e;
}
//=============================================================================
GraphAlgorithms::Graph
graphFromArguments(const ArrayOfVector& argIn, size_t first)
{
    GraphAlgorithms::index_t nbNodes = toCount(argIn[first], L"n");
    std::vector<GraphAlgorithms::index_t> s = toZeroBasedIndices(argIn[first + 1], L"s");
    std::vector<GraphAlgorithms::index_t> t = toZeroBasedIndices(argIn[first + 2], L"t");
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
    const bool directed = argIn[first + 3].asLogicalScalar();
    return GraphAlgorithms::Graph(nbNodes, std::move(s), std::move(t), directed);
}
//=============================================================================
} // namespace Nelson::GraphAlgorithmsGateway
//=============================================================================
