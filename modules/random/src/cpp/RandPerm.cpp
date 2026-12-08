//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "nlsBuildConfig.h"
#include "RandPerm.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "RandomInterface.hpp"
#include "Rng.hpp"
#include "NelsonConfiguration.hpp"
#include <algorithm>
#include <cmath>
#include <numeric>
#include <unordered_map>
#include <utility>
#include <vector>
//=============================================================================
namespace Nelson {
//=============================================================================
// Each method takes a fixed number of uniform values, drawn in one request:
// n for a full permutation, n - 1 for randperm(n, n), k when 4k < n, 2k
// otherwise.
static std::vector<double>
drawUniforms(int64_t count);
static ArrayOf
allocateRow(int64_t k, double*& values);
static void
sortedUniformsPermutation(double* p, int64_t n);
static void
insideOutPermutation(double* p, int64_t n);
static void
swapSelection(double* p, int64_t n, int64_t k);
static void
sequentialSelection(double* p, int64_t n, int64_t k);
//=============================================================================
ArrayOf
RandPerm(int64_t n)
{
    double* values = nullptr;
    ArrayOf res = allocateRow(n > 0 ? n : 0, values);
    if (n > 0) {
        sortedUniformsPermutation(values, n);
    }
    return res;
}
//=============================================================================
ArrayOf
RandPerm(int64_t n, int64_t k)
{
    double* values = nullptr;
    ArrayOf res = allocateRow(k > 0 ? k : 0, values);
    if (k <= 0) {
        return res;
    }
    if (4 * k < n) {
        swapSelection(values, n, k);
    } else if (k == n) {
        insideOutPermutation(values, n);
    } else {
        sequentialSelection(values, n, k);
    }
    return res;
}
//=============================================================================
std::vector<double>
drawUniforms(int64_t count)
{
    std::vector<double> u(static_cast<size_t>(count));
    if (count > 0) {
        RngEnsureEngine();
        auto* randEngine
            = static_cast<RandomInterface*>(NelsonConfiguration::getInstance()->getRandomEngine());
        if (randEngine == nullptr) {
            Error(L"Nelson:rng:engineNotInitialized", L"random engine not initialized.");
        }
        randEngine->getValuesAsDouble(
            u.data(), static_cast<indexType>(count), static_cast<indexType>(count));
    }
    return u;
}
//=============================================================================
ArrayOf
allocateRow(int64_t k, double*& values)
{
    values = static_cast<double*>(ArrayOf::allocateArrayOf(
        NLS_DOUBLE, static_cast<indexType>(k), Nelson::stringVector(), false));
    return ArrayOf(NLS_DOUBLE, Dimensions(1, static_cast<indexType>(k)), values, false);
}
//=============================================================================
// Indices of n uniform values in ascending order of value (ties keep index
// order). Indices are spread over buckets by value, in index order, then the
// buckets are sorted in parallel.
void
sortedUniformsPermutation(double* p, int64_t n)
{
    std::vector<double> u = drawUniforms(n);
    const int64_t nbBuckets = std::min<int64_t>(std::max<int64_t>(n / 1024, 1), 65536);
    const double scale = static_cast<double>(nbBuckets);
    auto bucketOf = [nbBuckets, scale](double value) {
        const auto b = static_cast<int64_t>(value * scale);
        return (b < nbBuckets) ? b : nbBuckets - 1;
    };
    // bucket b holds positions [first[b], first[b + 1])
    std::vector<int64_t> first(static_cast<size_t>(nbBuckets + 1), 0);
    for (int64_t i = 0; i < n; ++i) {
        ++first[bucketOf(u[i]) + 1];
    }
    for (int64_t b = 0; b < nbBuckets; ++b) {
        first[b + 1] += first[b];
    }
    std::vector<int64_t> next(first.begin(), first.end() - 1);
    for (int64_t i = 0; i < n; ++i) {
        p[next[bucketOf(u[i])]++] = static_cast<double>(i + 1);
    }
#if WITH_OPENMP
#pragma omp parallel for schedule(dynamic, 16) if (n > 65536)
#endif
    for (ompIndexType b = 0; b < (ompIndexType)nbBuckets; ++b) {
        std::vector<std::pair<double, double>> keys;
        keys.reserve(static_cast<size_t>(first[b + 1] - first[b]));
        for (int64_t i = first[b]; i < first[b + 1]; ++i) {
            keys.emplace_back(u[static_cast<size_t>(p[i]) - 1], p[i]);
        }
        std::sort(keys.begin(), keys.end());
        for (size_t i = 0; i < keys.size(); ++i) {
            p[first[b] + static_cast<int64_t>(i)] = keys[i].second;
        }
    }
}
//=============================================================================
// Inside-out shuffle: value i goes to a random place r among the first i,
// whose value moves to place i.
void
insideOutPermutation(double* p, int64_t n)
{
    std::vector<double> u = drawUniforms(n - 1);
    p[0] = 1;
    for (int64_t i = 1; i < n; ++i) {
        const auto r = static_cast<int64_t>(u[i - 1] * static_cast<double>(i + 1));
        p[i] = p[r];
        p[r] = static_cast<double>(i + 1);
    }
}
//=============================================================================
// Value i is taken at a random place among the m = n - i values left, whose
// last value fills the hole. Values never moved are their own index, so a
// small selection keeps only the moved ones.
void
swapSelection(double* p, int64_t n, int64_t k)
{
    std::vector<double> u = drawUniforms(k);
    if (n <= 64 * k) {
        std::vector<double> available(static_cast<size_t>(n));
        std::iota(available.begin(), available.end(), 1.0);
        for (int64_t i = 0; i < k; ++i) {
            const int64_t m = n - i;
            const auto j = static_cast<int64_t>(u[i] * static_cast<double>(m));
            p[i] = available[j];
            available[j] = available[m - 1];
        }
        return;
    }
    std::unordered_map<int64_t, double> moved;
    moved.reserve(static_cast<size_t>(2 * k));
    auto valueAt = [&moved](int64_t j) {
        auto it = moved.find(j);
        return (it == moved.end()) ? static_cast<double>(j + 1) : it->second;
    };
    for (int64_t i = 0; i < k; ++i) {
        const int64_t m = n - i;
        const auto j = static_cast<int64_t>(u[i] * static_cast<double>(m));
        p[i] = valueAt(j);
        moved[j] = valueAt(m - 1);
    }
}
//=============================================================================
// Values are selected in increasing order, each by the length of the gap
// before it (sequential sampling, one uniform value u per value: the gap is
// the first one whose probability of being exceeded falls to 1 - u or less;
// the last value is uniform among the values left). A second uniform value
// places each selected value by an inside-out shuffle.
void
sequentialSelection(double* p, int64_t n, int64_t k)
{
    std::vector<double> u = drawUniforms(2 * k);
    double top = static_cast<double>(n - k);
    double remaining = static_cast<double>(n);
    int64_t left = k;
    int64_t current = 0;
    for (int64_t i = 0; i < k; ++i) {
        int64_t gap = 0;
        if (left >= 2) {
            const double v = 1.0 - u[2 * i];
            double quotient = top / remaining;
            while (quotient > v) {
                ++gap;
                top -= 1.0;
                remaining -= 1.0;
                quotient = quotient * top / remaining;
            }
            remaining -= 1.0;
            --left;
        } else {
            gap = static_cast<int64_t>(std::floor(remaining * u[2 * i]));
        }
        current += gap + 1;
        const auto r = static_cast<int64_t>(u[2 * i + 1] * static_cast<double>(i + 1));
        p[i] = p[r];
        p[r] = static_cast<double>(current);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
