//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "firpmBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "i18n.hpp"
#include <algorithm>
#include <cmath>
#include <cstddef>
#include <limits>
#include <vector>
//=============================================================================
// Internal helper of firpm.m: the Remez exchange on a frequency grid.
//
// [alpha, dev, iext, response, iterations, converged] = ...
//     nelson.math.internal.firpm(nfcns, grid, des, wt)
//   grid       frequencies in [0, 1] (1 is the Nyquist frequency), increasing
//   des, wt    desired value and positive weight at each grid frequency
//   alpha      the nfcns coefficients of P(w) = sum(alpha(k + 1) * cos(k * w)),
//              the cosine polynomial that minimizes max(wt .* abs(des - P))
//   dev        the minimized weighted deviation
//   iext       grid indices (1-based) of the nfcns + 1 extremal frequencies
//   response   P at each grid frequency
//
// Method (Parks and McClellan, 1972; McClellan, Parks and Rabiner, 1973): on a
// trial set of nfcns + 1 grid points the best approximation has an error that
// alternates with a constant weighted magnitude; that deviation and the values
// of P on the set come from the barycentric form of the Lagrange interpolant in
// x = cos(w). The set is then replaced by the alternating extrema of the error
// over the whole grid, until it no longer changes.
//=============================================================================
namespace Nelson::SignalProcessingGateway {
//=============================================================================
namespace {
    //=========================================================================
    const double PI = 3.14159265358979323846;
    const indexType MAX_ITERATIONS = 250;
    //=========================================================================
    struct RemezProblem
    {
        indexType functionCount = 0;
        std::vector<double> x;
        std::vector<double> desired;
        std::vector<double> weight;
    };
    //=========================================================================
    struct RemezTrial
    {
        std::vector<indexType> extremal;
        std::vector<double> nodes;
        std::vector<double> barycentric;
        std::vector<double> values;
        double deviation = 0.;
    };
    //=========================================================================
    const double*
    realVector(ArrayOf& value, indexType expectedCount, const wchar_t* name)
    {
        if (!value.isNumeric() || value.isSparse() || value.isComplex() || !value.isVector()) {
            Error(L"Nelson:signal:firpm:realVectorExpected", L"%s must be a real vector.", name);
        }
        if (expectedCount != 0 && value.elementCount() != expectedCount) {
            Error(L"Nelson:signal:firpm:sizeMismatch",
                L"Grid, desired response and weights must have the same length.");
        }
        value.promoteType(NLS_DOUBLE);
        return static_cast<const double*>(value.dataPointer());
    }
    //=========================================================================
    // Barycentric weights 1 / prod(x(k) - x(j)), j ~= k, up to a common power
    // of two: the products are kept as mantissa and exponent, so that they
    // neither overflow nor underflow for long filters.
    void
    barycentricWeights(const std::vector<double>& nodes, std::vector<double>& weights)
    {
        size_t count = nodes.size();
        std::vector<double> mantissa(count);
        std::vector<int> exponent(count);
        for (size_t k = 0; k < count; ++k) {
            double product = 1.;
            int power = 0;
            double xk = nodes[k];
            for (size_t j = 0; j < count; ++j) {
                if (j == k) {
                    continue;
                }
                product *= (xk - nodes[j]);
                if ((j & 15) == 15) {
                    int step = 0;
                    product = std::frexp(product, &step);
                    power += step;
                }
            }
            int step = 0;
            product = std::frexp(product, &step);
            power += step;
            if (product == 0.) {
                Error(L"Nelson:signal:firpm:degenerateGrid",
                    L"Frequency grid has coincident points.");
            }
            mantissa[k] = product;
            exponent[k] = power;
        }
        int smallest = *std::min_element(exponent.begin(), exponent.end());
        weights.resize(count);
        for (size_t k = 0; k < count; ++k) {
            weights[k] = std::ldexp(1. / mantissa[k], smallest - exponent[k]);
        }
    }
    //=========================================================================
    // Deviation and interpolation data of the best approximation on a trial set.
    void
    solveOnTrialSet(const RemezProblem& problem, RemezTrial& trial)
    {
        size_t count = trial.extremal.size();
        trial.nodes.resize(count);
        for (size_t k = 0; k < count; ++k) {
            trial.nodes[k] = problem.x[static_cast<size_t>(trial.extremal[k])];
        }
        barycentricWeights(trial.nodes, trial.barycentric);
        double numerator = 0.;
        double denominator = 0.;
        double sign = 1.;
        for (size_t k = 0; k < count; ++k) {
            size_t g = static_cast<size_t>(trial.extremal[k]);
            numerator += trial.barycentric[k] * problem.desired[g];
            denominator += sign * trial.barycentric[k] / problem.weight[g];
            sign = -sign;
        }
        trial.deviation = numerator / denominator;
        trial.values.resize(count);
        sign = 1.;
        for (size_t k = 0; k < count; ++k) {
            size_t g = static_cast<size_t>(trial.extremal[k]);
            trial.values[k] = problem.desired[g] - sign * trial.deviation / problem.weight[g];
            sign = -sign;
        }
    }
    //=========================================================================
    // Value at x of the polynomial that takes trial.values at trial.nodes.
    double
    interpolate(const RemezTrial& trial, double x)
    {
        size_t count = trial.nodes.size();
        double numerator = 0.;
        double denominator = 0.;
        for (size_t k = 0; k < count; ++k) {
            double distance = x - trial.nodes[k];
            if (distance == 0.) {
                return trial.values[k];
            }
            double term = trial.barycentric[k] / distance;
            numerator += term * trial.values[k];
            denominator += term;
        }
        return numerator / denominator;
    }
    //=========================================================================
    void
    evaluateOnGrid(const RemezProblem& problem, const RemezTrial& trial,
        std::vector<double>& response, std::vector<double>& weightedError)
    {
        size_t gridCount = problem.x.size();
        response.resize(gridCount);
        weightedError.resize(gridCount);
        for (size_t g = 0; g < gridCount; ++g) {
            double value = interpolate(trial, problem.x[g]);
            response[g] = value;
            weightedError[g] = problem.weight[g] * (problem.desired[g] - value);
        }
    }
    //=========================================================================
    // Alternating extrema of the weighted error: one extremum is kept per run
    // of extrema of the same sign, then the smallest ones are dropped, by pairs
    // of neighbours or at the ends, until the requested count is reached.
    std::vector<indexType>
    alternatingExtrema(const std::vector<double>& weightedError, size_t wantedCount)
    {
        size_t gridCount = weightedError.size();
        std::vector<indexType> alternating;
        alternating.reserve(wantedCount + 8);
        for (size_t g = 0; g < gridCount; ++g) {
            double value = weightedError[g];
            bool isPeak = false;
            if (value > 0.) {
                isPeak = (g == 0 || value > weightedError[g - 1])
                    && (g + 1 == gridCount || value >= weightedError[g + 1]);
            } else if (value < 0.) {
                isPeak = (g == 0 || value < weightedError[g - 1])
                    && (g + 1 == gridCount || value <= weightedError[g + 1]);
            }
            if (!isPeak) {
                continue;
            }
            if (!alternating.empty()) {
                double last = weightedError[static_cast<size_t>(alternating.back())];
                if ((last > 0.) == (value > 0.)) {
                    if (std::abs(value) > std::abs(last)) {
                        alternating.back() = static_cast<indexType>(g);
                    }
                    continue;
                }
            }
            alternating.push_back(static_cast<indexType>(g));
        }
        auto magnitude = [&](size_t position) {
            return std::abs(weightedError[static_cast<size_t>(alternating[position])]);
        };
        while (alternating.size() > wantedCount) {
            size_t last = alternating.size() - 1;
            if (alternating.size() - wantedCount == 1) {
                if (magnitude(0) < magnitude(last)) {
                    alternating.erase(alternating.begin());
                } else {
                    alternating.pop_back();
                }
                continue;
            }
            size_t smallest = 0;
            for (size_t position = 1; position <= last; ++position) {
                if (magnitude(position) < magnitude(smallest)) {
                    smallest = position;
                }
            }
            if (smallest == 0) {
                alternating.erase(alternating.begin());
            } else if (smallest == last) {
                alternating.pop_back();
            } else {
                size_t neighbour = (magnitude(smallest - 1) < magnitude(smallest + 1))
                    ? smallest - 1
                    : smallest + 1;
                size_t first = std::min(smallest, neighbour);
                alternating.erase(alternating.begin() + static_cast<std::ptrdiff_t>(first),
                    alternating.begin() + static_cast<std::ptrdiff_t>(first) + 2);
            }
        }
        return alternating;
    }
    //=========================================================================
    // Cosine series coefficients of the interpolant: it is sampled at 2 * n - 1
    // equally spaced frequencies of the whole circle (n = functionCount), where
    // its even symmetry leaves n distinct values, and the inverse discrete
    // Fourier transform of these samples gives the coefficients.
    void
    cosineCoefficients(const RemezTrial& trial, indexType functionCount, double* alpha)
    {
        size_t n = static_cast<size_t>(functionCount);
        size_t period = 2 * n - 1;
        std::vector<double> cosine(period);
        for (size_t t = 0; t < period; ++t) {
            cosine[t] = std::cos(2. * PI * static_cast<double>(t) / static_cast<double>(period));
        }
        std::vector<double> samples(n);
        for (size_t m = 0; m < n; ++m) {
            samples[m] = interpolate(trial, cosine[m]);
        }
        for (size_t k = 0; k < n; ++k) {
            double sum = 0.;
            for (size_t m = 1; m < n; ++m) {
                sum += samples[m] * cosine[(k * m) % period];
            }
            double value = (samples[0] + 2. * sum) / static_cast<double>(period);
            alpha[k] = (k == 0) ? value : 2. * value;
        }
    }
    //=========================================================================
} // namespace
//=============================================================================
ArrayOfVector
firpmBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 4, 4);
    nargoutcheck(nLhs, 0, 6);
    double functionCountValue = argIn[0].asDoubleScalar();
    if (!std::isfinite(functionCountValue) || functionCountValue < 1
        || functionCountValue != std::floor(functionCountValue)) {
        Error(L"Nelson:signal:firpm:invalidFunctionCount",
            L"Number of basis functions must be a positive integer.");
    }
    RemezProblem problem;
    problem.functionCount = static_cast<indexType>(functionCountValue);
    ArrayOf gridArg = argIn[1];
    ArrayOf desiredArg = argIn[2];
    ArrayOf weightArg = argIn[3];
    const double* grid = realVector(gridArg, 0, L"Frequency grid");
    indexType gridCount = gridArg.elementCount();
    const double* desired = realVector(desiredArg, gridCount, L"Desired response");
    const double* weight = realVector(weightArg, gridCount, L"Weights");
    size_t wantedCount = static_cast<size_t>(problem.functionCount) + 1;
    if (static_cast<size_t>(gridCount) < wantedCount) {
        Error(L"Nelson:signal:firpm:gridTooSmall",
            L"Frequency grid has too few points for the filter order.");
    }
    size_t gridSize = static_cast<size_t>(gridCount);
    problem.x.resize(gridSize);
    problem.desired.assign(desired, desired + gridSize);
    problem.weight.assign(weight, weight + gridSize);
    double largestDesired = 0.;
    for (size_t g = 0; g < gridSize; ++g) {
        if (!std::isfinite(grid[g]) || !std::isfinite(desired[g]) || !std::isfinite(weight[g])
            || weight[g] <= 0.) {
            Error(L"Nelson:signal:firpm:invalidGridValues",
                L"Desired response must be finite and weights must be positive and finite.");
        }
        if (g > 0 && grid[g] <= grid[g - 1]) {
            Error(L"Nelson:signal:firpm:gridNotIncreasing",
                L"Frequency grid must be strictly increasing.");
        }
        problem.x[g] = std::cos(PI * grid[g]);
        largestDesired = std::max(largestDesired, std::abs(desired[g]));
    }

    // Trial set: grid points spread evenly over the grid.
    RemezTrial trial;
    trial.extremal.resize(wantedCount);
    for (size_t k = 0; k < wantedCount; ++k) {
        trial.extremal[k]
            = static_cast<indexType>((k * (gridSize - 1)) / static_cast<size_t>(wantedCount - 1));
    }

    std::vector<double> response;
    std::vector<double> weightedError;
    std::vector<indexType> bestExtremal = trial.extremal;
    double bestDeviation = -1.;
    double negligible = std::numeric_limits<double>::epsilon() * std::max(1., largestDesired);
    indexType iterations = 0;
    bool converged = false;
    int stalled = 0;
    while (iterations < MAX_ITERATIONS) {
        ++iterations;
        solveOnTrialSet(problem, trial);
        double deviation = std::abs(trial.deviation);
        if (!std::isfinite(deviation)) {
            trial.extremal = bestExtremal;
            break;
        }
        evaluateOnGrid(problem, trial, response, weightedError);
        double gridDeviation = 0.;
        for (double we : weightedError) {
            gridDeviation = std::max(gridDeviation, std::abs(we));
        }
        if (gridDeviation <= negligible) {
            // the desired response is reproduced over the whole grid, not just
            // on the current trial set
            converged = true;
            break;
        }
        if (deviation < bestDeviation * (1. - 1e-9)) {
            // the deviation must not decrease: numerical breakdown
            trial.extremal = bestExtremal;
            break;
        }
        if (deviation <= bestDeviation * (1. + 1e-14)) {
            ++stalled;
        } else {
            stalled = 0;
        }
        if (deviation >= bestDeviation) {
            bestDeviation = deviation;
            bestExtremal = trial.extremal;
        }
        std::vector<indexType> next = alternatingExtrema(weightedError, wantedCount);
        if (next.size() != wantedCount) {
            break;
        }
        if (next == trial.extremal || stalled >= 3) {
            converged = true;
            break;
        }
        trial.extremal = next;
    }
    // final data on the retained set
    solveOnTrialSet(problem, trial);
    evaluateOnGrid(problem, trial, response, weightedError);

    ArrayOfVector retval;
    ArrayOf alpha = ArrayOf::doubleRowVector(problem.functionCount);
    cosineCoefficients(
        trial, problem.functionCount, static_cast<double*>(const_cast<void*>(alpha.dataPointer())));
    retval << alpha;
    if (nLhs > 1) {
        // the deviation is the largest weighted ripple over the whole grid,
        // which matches the reported error field of res
        double maxWeightedError = 0.;
        for (double we : weightedError) {
            maxWeightedError = std::max(maxWeightedError, std::abs(we));
        }
        retval << ArrayOf::doubleScalar(maxWeightedError);
    }
    if (nLhs > 2) {
        ArrayOf iext = ArrayOf::doubleRowVector(static_cast<indexType>(wantedCount));
        double* iextData = static_cast<double*>(const_cast<void*>(iext.dataPointer()));
        for (size_t k = 0; k < wantedCount; ++k) {
            iextData[k] = static_cast<double>(trial.extremal[k] + 1);
        }
        retval << iext;
    }
    if (nLhs > 3) {
        ArrayOf responseArray = ArrayOf::doubleRowVector(gridCount);
        double* responseData = static_cast<double*>(const_cast<void*>(responseArray.dataPointer()));
        std::copy(response.begin(), response.end(), responseData);
        retval << responseArray;
    }
    if (nLhs > 4) {
        retval << ArrayOf::doubleScalar(static_cast<double>(iterations));
    }
    if (nLhs > 5) {
        retval << ArrayOf::logicalScalar(converged);
    }
    return retval;
}
//=============================================================================
} // namespace Nelson::SignalProcessingGateway
//=============================================================================
