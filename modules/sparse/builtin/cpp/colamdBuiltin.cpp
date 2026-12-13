//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "colamdBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "Interface.hpp"
#include "SparsePatternHelpers.hpp"
#include <Eigen/OrderingMethods>
#include <Eigen/Sparse>
#include <algorithm>
#include <cmath>
#include <limits>
#include <string>
#include <vector>
//=============================================================================
using namespace Nelson;
using namespace Nelson::SparsePatternHelpers;
//=============================================================================
namespace {
//=============================================================================
constexpr size_t STATISTICS_LENGTH = 20;
//=============================================================================
struct ColamdKnobs
{
    // rows with more than max(16, denseRow * sqrt(columns)) entries are ignored
    double denseRow = 10.;
    // columns with more than max(16, denseColumn * sqrt(min(rows, columns))) entries are
    // ordered last
    double denseColumn = 10.;
    // print the knobs and the statistics
    bool print = false;
};
//=============================================================================
ColamdKnobs
parseKnobs(const ArrayOf& value)
{
    ColamdKnobs knobs;
    if (!value.isNumeric() || value.isComplex() || value.isSparse()
        || (!value.isEmpty() && !value.isVector())) {
        Error(L"Nelson:colamd:invalidKnobs", L"KNOBS must be a real numeric vector.");
    }
    ArrayOf asDouble(value);
    asDouble.promoteType(NLS_DOUBLE);
    const double* data = static_cast<const double*>(asDouble.dataPointer());
    indexType count = asDouble.elementCount();
    if (count > 0) {
        knobs.denseRow = data[0];
    }
    if (count > 1) {
        knobs.denseColumn = data[1];
    }
    if (count > 2) {
        knobs.print = (data[2] != 0.);
    }
    return knobs;
}
//=============================================================================
// Largest number of entries a row or column can have without being dense.
signedIndexType
denseLimit(double knob, signedIndexType scale, signedIndexType length)
{
    if (knob < 0.) {
        // only a completely dense row or column is removed
        return std::max<signedIndexType>(length - 1, 0);
    }
    double limit = std::max(16., knob * std::sqrt(static_cast<double>(scale)));
    if (!(limit < static_cast<double>(length))) {
        return length;
    }
    return static_cast<signedIndexType>(limit);
}
//=============================================================================
// The ordering kernel expects each limit as a fraction of the other dimension.
double
limitAsFraction(signedIndexType limit, signedIndexType length)
{
    if (length <= 0) {
        return 1.;
    }
    return (static_cast<double>(limit) + 0.5) / static_cast<double>(length);
}
//=============================================================================
template <class IndexType>
bool
columnOrder(const ColumnPattern& pattern, double workspaceLength, double* kernelKnobs,
    std::vector<signedIndexType>& order, std::vector<double>& statistics)
{
    namespace Colamd = Eigen::internal::Colamd;
    const size_t nCol = static_cast<size_t>(pattern.columns);
    std::vector<IndexType> workspace(static_cast<size_t>(workspaceLength));
    std::vector<IndexType> p(nCol + 1);
    for (size_t j = 0; j <= nCol; ++j) {
        p[j] = static_cast<IndexType>(pattern.columnStart[j]);
    }
    for (size_t k = 0; k < pattern.rowIndex.size(); ++k) {
        workspace[k] = static_cast<IndexType>(pattern.rowIndex[k]);
    }
    IndexType kernelStatistics[Colamd::NStats];
    bool done = Colamd::compute_ordering(static_cast<IndexType>(pattern.rows),
        static_cast<IndexType>(pattern.columns), static_cast<IndexType>(workspace.size()),
        workspace.data(), p.data(), kernelKnobs, kernelStatistics);
    if (!done) {
        return false;
    }
    order.resize(nCol);
    for (size_t j = 0; j < nCol; ++j) {
        order[j] = static_cast<signedIndexType>(p[j]);
    }
    statistics.assign(STATISTICS_LENGTH, 0.);
    // dense or empty rows ignored, dense or empty columns ignored, garbage collections
    statistics[0] = static_cast<double>(kernelStatistics[Colamd::DenseRow]);
    statistics[1] = static_cast<double>(kernelStatistics[Colamd::DenseCol]);
    statistics[2] = static_cast<double>(kernelStatistics[Colamd::DefragCount]);
    // validity of the input pattern: status, then 1-based column and row indices
    statistics[3] = static_cast<double>(kernelStatistics[Colamd::Status]);
    statistics[4] = static_cast<double>(kernelStatistics[Colamd::Info1] + 1);
    statistics[5] = static_cast<double>(kernelStatistics[Colamd::Info2] + 1);
    statistics[6] = static_cast<double>(kernelStatistics[Colamd::Info3]);
    return true;
}
//=============================================================================
std::wstring
formatKnob(double value)
{
    if (value == std::floor(value) && std::fabs(value) < 1e15) {
        return std::to_wstring(static_cast<long long>(value));
    }
    return std::to_wstring(value);
}
//=============================================================================
void
printReport(Interface* io, const ColamdKnobs& knobs, signedIndexType rowLimit,
    signedIndexType columnLimit, const std::vector<double>& statistics)
{
    std::wstring report;
    report += L"colamd: knobs(1) = " + formatKnob(knobs.denseRow) + L", rows with more than "
        + std::to_wstring(static_cast<long long>(rowLimit)) + L" entries are ignored.\n";
    report += L"colamd: knobs(2) = " + formatKnob(knobs.denseColumn) + L", columns with more than "
        + std::to_wstring(static_cast<long long>(columnLimit)) + L" entries are ordered last.\n";
    report += L"colamd: dense or empty rows ignored: "
        + std::to_wstring(static_cast<long long>(statistics[0])) + L"\n";
    report += L"colamd: dense or empty columns ignored: "
        + std::to_wstring(static_cast<long long>(statistics[1])) + L"\n";
    report += L"colamd: garbage collections: "
        + std::to_wstring(static_cast<long long>(statistics[2])) + L"\n";
    io->outputMessage(report);
}
//=============================================================================
} // namespace
//=============================================================================
ArrayOfVector
Nelson::SparseGateway::colamdBuiltin(Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    namespace Colamd = Eigen::internal::Colamd;
    nargincheck(argIn, 1, 2);
    nargoutcheck(nLhs, 0, 2);
    checkOrderingInput(argIn[0]);
    ColamdKnobs knobs;
    if (argIn.size() == 2) {
        knobs = parseKnobs(argIn[1]);
    }
    ColumnPattern pattern = columnPattern(argIn[0], false, "colamd");
    const signedIndexType nRow = pattern.rows;
    const signedIndexType nCol = pattern.columns;
    signedIndexType rowLimit = denseLimit(knobs.denseRow, nCol, nCol);
    signedIndexType columnLimit = denseLimit(knobs.denseColumn, std::min(nRow, nCol), nRow);
    double kernelKnobs[Colamd::NKnobs];
    Colamd::set_defaults(kernelKnobs);
    kernelKnobs[Colamd::DenseRow] = limitAsFraction(rowLimit, nCol);
    kernelKnobs[Colamd::DenseCol] = limitAsFraction(columnLimit, nRow);

    std::vector<signedIndexType> order;
    std::vector<double> statistics(STATISTICS_LENGTH, 0.);
    if (nCol > 0) {
        const double nnz = static_cast<double>(pattern.rowIndex.size());
        // same count for every index type: it only depends on the number of fields
        const double workspaceLength = static_cast<double>(
            Colamd::recommended<long long>(static_cast<long long>(pattern.rowIndex.size()),
                static_cast<long long>(nRow), static_cast<long long>(nCol)));
        bool done = false;
        if (workspaceLength + nnz < static_cast<double>(std::numeric_limits<int>::max())) {
            done = columnOrder<int>(pattern, workspaceLength, kernelKnobs, order, statistics);
        } else {
            done = columnOrder<signedIndexType>(
                pattern, workspaceLength, kernelKnobs, order, statistics);
        }
        if (!done) {
            Error(L"Nelson:colamd:orderingFailed", L"Column ordering failed.");
        }
    }
    if (knobs.print) {
        printReport(eval->getInterface(), knobs, rowLimit, columnLimit, statistics);
    }
    ArrayOfVector retval;
    retval << permutationToArray(order);
    if (nLhs > 1) {
        retval << ArrayOf::doubleRowVector(statistics);
    }
    return retval;
}
//=============================================================================
