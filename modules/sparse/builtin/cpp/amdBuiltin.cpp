//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "amdBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "SparsePatternHelpers.hpp"
#include <Eigen/OrderingMethods>
#include <Eigen/Sparse>
#include <algorithm>
#include <cmath>
#include <iterator>
#include <limits>
#include <vector>
//=============================================================================
using namespace Nelson;
using namespace Nelson::SparsePatternHelpers;
//=============================================================================
namespace {
//=============================================================================
struct AmdOptions
{
    // nodes with more than max(16, dense * sqrt(n)) neighbors are ordered last
    double dense = 10.0;
    // aggressive absorption is always performed by the ordering kernel
    bool aggressive = true;
};
//=============================================================================
AmdOptions
parseOptions(const ArrayOf& opts)
{
    AmdOptions options;
    if (!opts.isStruct() || !opts.isScalar()) {
        Error(L"Nelson:amd:invalidOptions", L"OPTS must be a scalar struct.");
    }
    if (opts.isField("dense")) {
        ArrayOf value = opts.field("dense");
        if (!value.isScalar() || !value.isNumeric() || value.isComplex() || value.isSparse()) {
            Error(L"Nelson:amd:invalidOptions", L"OPTS.dense must be a real scalar.");
        }
        options.dense = value.asDoubleScalar();
    }
    if (opts.isField("aggressive")) {
        ArrayOf value = opts.field("aggressive");
        if (!value.isScalar() || (!value.isNumeric() && !value.isLogical()) || value.isComplex()
            || value.isSparse()) {
            Error(L"Nelson:amd:invalidOptions", L"OPTS.aggressive must be a real scalar.");
        }
        options.aggressive = (value.asDoubleScalar() != 0.);
    }
    return options;
}
//=============================================================================
// Pattern of A + A' without its diagonal, from the off-diagonal pattern of A.
void
symmetricPattern(const ColumnPattern& pattern, std::vector<signedIndexType>& start,
    std::vector<signedIndexType>& index)
{
    const size_t n = static_cast<size_t>(pattern.columns);
    const size_t nnz = pattern.rowIndex.size();
    // pattern of A', by counting: its columns come out in increasing row order
    std::vector<signedIndexType> transposedStart(n + 1, 0);
    for (size_t p = 0; p < nnz; ++p) {
        transposedStart[static_cast<size_t>(pattern.rowIndex[p]) + 1]++;
    }
    for (size_t j = 0; j < n; ++j) {
        transposedStart[j + 1] += transposedStart[j];
    }
    std::vector<signedIndexType> transposedIndex(nnz);
    std::vector<signedIndexType> next(transposedStart.begin(), transposedStart.end() - 1);
    for (size_t j = 0; j < n; ++j) {
        for (signedIndexType p = pattern.columnStart[j]; p < pattern.columnStart[j + 1]; ++p) {
            size_t row = static_cast<size_t>(pattern.rowIndex[static_cast<size_t>(p)]);
            transposedIndex[static_cast<size_t>(next[row]++)] = static_cast<signedIndexType>(j);
        }
    }
    // column by column union of the two sorted patterns
    start.assign(n + 1, 0);
    index.clear();
    index.reserve(2 * nnz);
    for (size_t j = 0; j < n; ++j) {
        std::set_union(pattern.rowIndex.begin() + pattern.columnStart[j],
            pattern.rowIndex.begin() + pattern.columnStart[j + 1],
            transposedIndex.begin() + transposedStart[j],
            transposedIndex.begin() + transposedStart[j + 1], std::back_inserter(index));
        start[j + 1] = static_cast<signedIndexType>(index.size());
    }
}
//=============================================================================
// Approximate minimum degree ordering of a symmetric pattern given without its
// diagonal. order[k] is the node eliminated at step k.
template <class StorageIndex>
std::vector<signedIndexType>
minimumDegreeOrder(
    const std::vector<signedIndexType>& start, const std::vector<signedIndexType>& index)
{
    const size_t n = start.size() - 1;
    Eigen::SparseMatrix<float, Eigen::ColMajor, StorageIndex> C(
        static_cast<Eigen::Index>(n), static_cast<Eigen::Index>(n));
    C.resizeNonZeros(static_cast<Eigen::Index>(index.size() + n));
    StorageIndex* outer = C.outerIndexPtr();
    StorageIndex* inner = C.innerIndexPtr();
    StorageIndex count = 0;
    // the kernel needs the structural diagonal: a node without it is handled as dense
    for (size_t j = 0; j < n; ++j) {
        outer[j] = count;
        bool diagonalStored = false;
        for (signedIndexType p = start[j]; p < start[j + 1]; ++p) {
            signedIndexType row = index[static_cast<size_t>(p)];
            if (!diagonalStored && row > static_cast<signedIndexType>(j)) {
                inner[count++] = static_cast<StorageIndex>(j);
                diagonalStored = true;
            }
            inner[count++] = static_cast<StorageIndex>(row);
        }
        if (!diagonalStored) {
            inner[count++] = static_cast<StorageIndex>(j);
        }
    }
    outer[n] = count;
    std::fill(C.valuePtr(), C.valuePtr() + count, 0.f);
    Eigen::PermutationMatrix<Eigen::Dynamic, Eigen::Dynamic, StorageIndex> permutation;
    Eigen::internal::minimum_degree_ordering(C, permutation);
    std::vector<signedIndexType> order(n);
    for (size_t k = 0; k < n; ++k) {
        order[k]
            = static_cast<signedIndexType>(permutation.indices()(static_cast<Eigen::Index>(k)));
    }
    return order;
}
//=============================================================================
std::vector<signedIndexType>
minimumDegreeOrder(
    const std::vector<signedIndexType>& start, const std::vector<signedIndexType>& index)
{
    const size_t n = start.size() - 1;
    if (n == 0) {
        return {};
    }
    // workspace needed by the kernel, with its elbow room
    const double entries = static_cast<double>(index.size() + n);
    const double workspace = entries + entries / 5. + 2. * static_cast<double>(n) + 16.;
    if (workspace < static_cast<double>(std::numeric_limits<int>::max())) {
        return minimumDegreeOrder<int>(start, index);
    }
    return minimumDegreeOrder<signedIndexType>(start, index);
}
//=============================================================================
std::vector<signedIndexType>
approximateMinimumDegree(const ArrayOf& A, const AmdOptions& options)
{
    ColumnPattern pattern = columnPattern(A, true, "amd");
    std::vector<signedIndexType> start;
    std::vector<signedIndexType> index;
    symmetricPattern(pattern, start, index);
    const size_t n = start.size() - 1;
    // dense nodes are left out of the ordering and placed last
    std::vector<signedIndexType> denseNodes;
    if (options.dense >= 0.) {
        const double threshold = std::max(16., options.dense * std::sqrt(static_cast<double>(n)));
        for (size_t j = 0; j < n; ++j) {
            if (static_cast<double>(start[j + 1] - start[j]) > threshold) {
                denseNodes.push_back(static_cast<signedIndexType>(j));
            }
        }
    }
    if (denseNodes.empty()) {
        return minimumDegreeOrder(start, index);
    }
    std::vector<signedIndexType> label(n, 0);
    for (signedIndexType node : denseNodes) {
        label[static_cast<size_t>(node)] = -1;
    }
    std::vector<signedIndexType> keptNodes;
    keptNodes.reserve(n - denseNodes.size());
    for (size_t j = 0; j < n; ++j) {
        if (label[j] == 0) {
            label[j] = static_cast<signedIndexType>(keptNodes.size());
            keptNodes.push_back(static_cast<signedIndexType>(j));
        }
    }
    std::vector<signedIndexType> reducedStart(keptNodes.size() + 1, 0);
    std::vector<signedIndexType> reducedIndex;
    reducedIndex.reserve(index.size());
    for (size_t k = 0; k < keptNodes.size(); ++k) {
        size_t j = static_cast<size_t>(keptNodes[k]);
        for (signedIndexType p = start[j]; p < start[j + 1]; ++p) {
            signedIndexType neighbor = label[static_cast<size_t>(index[static_cast<size_t>(p)])];
            if (neighbor >= 0) {
                reducedIndex.push_back(neighbor);
            }
        }
        reducedStart[k + 1] = static_cast<signedIndexType>(reducedIndex.size());
    }
    std::vector<signedIndexType> order = minimumDegreeOrder(reducedStart, reducedIndex);
    for (signedIndexType& node : order) {
        node = keptNodes[static_cast<size_t>(node)];
    }
    // dense nodes last, the sparsest first
    std::stable_sort(
        denseNodes.begin(), denseNodes.end(), [&start](signedIndexType a, signedIndexType b) {
            return (start[static_cast<size_t>(a) + 1] - start[static_cast<size_t>(a)])
                < (start[static_cast<size_t>(b) + 1] - start[static_cast<size_t>(b)]);
        });
    order.insert(order.end(), denseNodes.begin(), denseNodes.end());
    return order;
}
//=============================================================================
} // namespace
//=============================================================================
ArrayOfVector
Nelson::SparseGateway::amdBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 1);
    checkOrderingInput(argIn[0]);
    if (argIn[0].rows() != argIn[0].columns()) {
        Error(L"Nelson:sparse:squareMatrixExpected", L"Matrix must be square.");
    }
    AmdOptions options;
    if (argIn.size() == 2) {
        options = parseOptions(argIn[1]);
    }
    return permutationToArray(approximateMinimumDegree(argIn[0], options));
}
//=============================================================================
