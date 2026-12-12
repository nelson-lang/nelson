//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOBrushData.hpp"
#include <algorithm>
#include <cmath>
#include "nlsBuildConfig.h"
#include "omp_for_loop.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScatterSeries.hpp"
#include "GOLimitsInRange.hpp"
#include "GOList.hpp"
#include "GraphicsObject.hpp"
#include "GOAxis.hpp"
#include "GOSymbolProperty.hpp"
#include "GOLineStyleProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOAutoFlatColorProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOArrayOfProperty.hpp"
#include "MinMaxHelpers.hpp"
#include "RenderHelpers.hpp"
#include "GOCallbackProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOColorVectorProperty.hpp"
#include "GOScalarAlphaProperty.hpp"
#include "GOCommonProperties.hpp"
#ifdef NELSON_WITHOUT_RANDOM_MODULE
#include <random>
#else
#include "SimdTwisterDraws.hpp"
#include "GOVariableProperty.hpp"
#endif
#include <utility>
//=============================================================================
namespace Nelson {
//=============================================================================
namespace {
    //=============================================================================
    static std::vector<double>
    defaultScatterColor()
    {
        return { 0, 0.4470, 0.7410 };
    }
    //=============================================================================
    // Reports the CData range when the scatter is color-mapped (per-point scalar CData).
    // Follows the rendering decision in MarkerCDataColor so CLim matches what is drawn: an
    // empty CData, an Nx3 RGB list or a single RGB row are true-color and do not drive CLim.
    // Returns false and leaves cmin/cmax untouched in those cases.
    static bool
    mappedCDataRange(const ArrayOf& cdata, size_t pointCount, double& cmin, double& cmax)
    {
        if (cdata.isEmpty() || IsMarkerRGBCData(cdata, pointCount)) {
            return false;
        }
        cmin = ArrayOfMin(cdata);
        cmax = ArrayOfMax(cdata);
        return true;
    }
    //=============================================================================
    static double
    sizeDataAt(const std::vector<double>& sizeData, size_t pointIndex)
    {
        if (sizeData.size() == 1) {
            return sizeData[0];
        }
        if (pointIndex < sizeData.size()) {
            return sizeData[pointIndex];
        }
        return 36.;
    }
    //=============================================================================
    static void
    appendAlpha(std::vector<double>& color, const std::vector<double>& alphaData, bool isFlat,
        double scalarAlpha, size_t pointIndex)
    {
        if (!isFlat) {
            color.push_back(scalarAlpha);
            return;
        }
        if (alphaData.empty()) {
            color.push_back(1.);
        } else if (alphaData.size() == 1) {
            color.push_back(alphaData[0]);
        } else if (pointIndex < alphaData.size()) {
            color.push_back(alphaData[pointIndex]);
        } else {
            color.push_back(1.);
        }
    }
    //=============================================================================
    static bool
    isDrawableColor(const std::vector<double>& color)
    {
        return color.size() >= 3 && color[0] != -1;
    }
    //=============================================================================
    static bool
    appendRgbaColor(std::vector<double>& rgbaColors, const std::vector<double>& color)
    {
        if (!isDrawableColor(color)) {
            return false;
        }
        rgbaColors.push_back(color[0]);
        rgbaColors.push_back(color[1]);
        rgbaColors.push_back(color[2]);
        rgbaColors.push_back(color.size() > 3 ? color[3] : 1.);
        return true;
    }
    //=============================================================================
    static void
    ensureColorSpec(std::vector<double>& color)
    {
        if (color.size() < 3) {
            color = defaultScatterColor();
        }
    }
    //=============================================================================
    // The jitter stream: 'simdTwister' of seed 4514, apart from rng, restarted for each
    // series. Each jittered axis, x then y then z, takes count values (uniform, or
    // normal for randn) then count uniform values.
    constexpr uint32_t JITTER_STREAM_SEED = 4514;
    //=============================================================================
    static std::vector<std::vector<double>>
    jitterDraws(size_t count, const std::vector<bool>& normals)
    {
#ifndef NELSON_WITHOUT_RANDOM_MODULE
        std::vector<SimdTwisterBlock> blocks;
        for (bool normal : normals) {
            blocks.push_back({ count, normal });
            blocks.push_back({ count, false });
        }
        return simdTwisterDraws(JITTER_STREAM_SEED, blocks);
#else
        std::mt19937 engine(JITTER_STREAM_SEED);
        std::uniform_real_distribution<double> uniform(0., 1.);
        std::normal_distribution<double> gaussian(0., 1.);
        std::vector<std::vector<double>> draws;
        for (bool normal : normals) {
            std::vector<double> values(count);
            std::vector<double> next(count);
            for (double& value : values) {
                value = normal ? gaussian(engine) : uniform(engine);
            }
            for (double& value : next) {
                value = uniform(engine);
            }
            draws.push_back(values);
            draws.push_back(next);
        }
        return draws;
#endif
    }
    //=============================================================================
    // Offsets of one axis: magnitudes from its first draws (uniform for rand and
    // density, absolute normal for randn) mapped onto [0, width/2] from their smallest
    // to their largest, so one point stays and one moves by half the width; the
    // points of the floor(n/2) smallest next draws go to the negative side.
    static std::vector<double>
    baseJitterOffsets(std::vector<double> offsets, const std::vector<double>& next, double width)
    {
        const size_t count = offsets.size();
        if (count == 0 || next.size() != count) {
            return std::vector<double>(count, 0.);
        }
        for (double& value : offsets) {
            value = std::abs(value);
        }
        auto range = std::minmax_element(offsets.begin(), offsets.end());
        const double lowest = *range.first;
        const double spread = *range.second - lowest;
        std::vector<size_t> order(count);
        for (size_t k = 0; k < count; k++) {
            order[k] = k;
        }
        std::stable_sort(
            order.begin(), order.end(), [&next](size_t a, size_t b) { return next[a] < next[b]; });
        std::vector<double> signs(count, 1.);
        for (size_t k = 0; k < count / 2; k++) {
            signs[order[k]] = -1.;
        }
        for (size_t k = 0; k < count; k++) {
            const double magnitude = spread > 0. ? (offsets[k] - lowest) / spread : 0.;
            offsets[k] = signs[k] * magnitude * width / 2.;
        }
        return offsets;
    }
    //=============================================================================
    static double
    medianOf(std::vector<double> values)
    {
        size_t half = values.size() / 2;
        std::nth_element(values.begin(), values.begin() + half, values.end());
        double upper = values[half];
        if (values.size() % 2 == 1) {
            return upper;
        }
        return (upper + *std::max_element(values.begin(), values.begin() + half)) / 2.;
    }
    //=============================================================================
    // Above this count, the density is summed on a grid instead of over every pair.
    constexpr size_t EXACT_DENSITY_MAX_COUNT = 2000;
    constexpr size_t DENSITY_GRID_SIZE = 2048;
    //=============================================================================
    // Same weights as the exact sum, from the counts linearly binned on a grid, convolved
    // with the kernel cut at 6 bandwidths, then interpolated at each value.
    static std::vector<double>
    binnedDensityWeights(const std::vector<double>& values, double bandwidth)
    {
        auto range = std::minmax_element(values.begin(), values.end());
        double low = *range.first - 6. * bandwidth;
        double high = *range.second + 6. * bandwidth;
        double step = (high - low) / static_cast<double>(DENSITY_GRID_SIZE - 1);
        std::vector<double> counts(DENSITY_GRID_SIZE, 0.);
        for (double v : values) {
            double position = (v - low) / step;
            size_t index = std::min(static_cast<size_t>(position), DENSITY_GRID_SIZE - 2);
            double fraction = position - static_cast<double>(index);
            counts[index] += 1. - fraction;
            counts[index + 1] += fraction;
        }
        ompIndexType reach = static_cast<ompIndexType>(std::ceil(6. * bandwidth / step));
        std::vector<double> kernel(static_cast<size_t>(reach) + 1);
        for (ompIndexType j = 0; j <= reach; j++) {
            double d = static_cast<double>(j) * step / bandwidth;
            kernel[static_cast<size_t>(j)] = std::exp(-0.5 * d * d);
        }
        std::vector<double> grid(DENSITY_GRID_SIZE, 0.);
        ompIndexType size = static_cast<ompIndexType>(DENSITY_GRID_SIZE);
        OMP_PARALLEL_FOR_LOOP(DENSITY_GRID_SIZE)
        for (ompIndexType i = 0; i < size; i++) {
            double sum = 0.;
            ompIndexType first = std::max<ompIndexType>(0, i - reach);
            ompIndexType last = std::min<ompIndexType>(size - 1, i + reach);
            for (ompIndexType j = first; j <= last; j++) {
                sum += counts[static_cast<size_t>(j)]
                    * kernel[static_cast<size_t>(j > i ? j - i : i - j)];
            }
            grid[static_cast<size_t>(i)] = sum / bandwidth;
        }
        std::vector<double> weights(values.size());
        for (size_t k = 0; k < values.size(); k++) {
            double position = (values[k] - low) / step;
            size_t index = std::min(static_cast<size_t>(position), DENSITY_GRID_SIZE - 2);
            double fraction = position - static_cast<double>(index);
            weights[k] = grid[index] * (1. - fraction) + grid[index + 1] * fraction;
        }
        return weights;
    }
    //=============================================================================
    // Gaussian kernel density of the values at each value, weighted by their count:
    // the bandwidth comes from the median absolute deviation (or the range when it is
    // zero, or 1 when all values are equal); a single value has no density shape.
    static std::vector<double>
    densityWeights(const std::vector<double>& values)
    {
        size_t count = values.size();
        std::vector<double> weights(count, 0.);
        if (count < 2) {
            return weights;
        }
        double center = medianOf(values);
        std::vector<double> deviations(count);
        for (size_t k = 0; k < count; k++) {
            deviations[k] = std::abs(values[k] - center);
        }
        double sigma = medianOf(deviations) / 0.6745;
        if (!(sigma > 0.)) {
            auto range = std::minmax_element(values.begin(), values.end());
            sigma = *range.second - *range.first;
        }
        double bandwidth
            = sigma > 0. ? sigma * std::pow(4. / (3. * static_cast<double>(count)), 0.2) : 1.;
        if (count > EXACT_DENSITY_MAX_COUNT) {
            return binnedDensityWeights(values, bandwidth);
        }
        OMP_PARALLEL_FOR_LOOP(count)
        for (ompIndexType k = 0; k < static_cast<ompIndexType>(count); k++) {
            double sum = 0.;
            for (double v : values) {
                double d = (values[k] - v) / bandwidth;
                sum += std::exp(-0.5 * d * d);
            }
            weights[k] = sum / bandwidth;
        }
        return weights;
    }
    //=============================================================================
    static void
    applyJitter(std::vector<double>& values, const std::vector<double>& otherValues,
        const std::wstring& mode, const std::wstring& direction, double width,
        const std::vector<double>& draws, const std::vector<double>& next)
    {
        if (values.empty() || mode == GO_PROPERTY_VALUE_NONE_STR || width == 0.
            || draws.size() != values.size()) {
            return;
        }
        std::vector<double> offsets = baseJitterOffsets(draws, next, width);
        if (mode == L"density") {
            // the points sharing a value spread with the density of their other coordinate,
            // relative to the densest point of all the groups
            std::vector<size_t> order(values.size());
            for (size_t k = 0; k < order.size(); k++) {
                order[k] = k;
            }
            // NaN values sort last, each one in a group of its own
            std::stable_sort(order.begin(), order.end(), [&values](size_t a, size_t b) {
                return std::isnan(values[b]) ? !std::isnan(values[a]) : values[a] < values[b];
            });
            std::vector<double> scales(values.size(), 0.);
            double largest = 0.;
            size_t first = 0;
            while (first < order.size()) {
                size_t last = first + 1;
                while (last < order.size() && values[order[last]] == values[order[first]]) {
                    last++;
                }
                std::vector<double> others;
                others.reserve(last - first);
                for (size_t k = first; k < last; k++) {
                    size_t index = order[k];
                    others.push_back(index < otherValues.size() ? otherValues[index] : 0.);
                }
                std::vector<double> weights = densityWeights(others);
                for (size_t k = first; k < last; k++) {
                    scales[order[k]] = weights[k - first];
                    largest = std::max(largest, weights[k - first]);
                }
                first = last;
            }
            for (size_t k = 0; k < values.size(); k++) {
                offsets[k] *= largest > 0. ? scales[k] / largest : 0.;
            }
        }
        for (size_t k = 0; k < values.size(); k++) {
            double offset = offsets[k];
            if (direction == L"positive") {
                offset = std::abs(offset);
            } else if (direction == L"negative") {
                offset = -std::abs(offset);
            }
            values[k] += offset;
        }
    }
    //=============================================================================
} // namespace
//=============================================================================
void
GOScatterSeries::applyJitterProperties(GraphicsObject* object, std::vector<double>& xs,
    std::vector<double>& ys, std::vector<double>& zs)
{
    if (!object->findProperty(GO_X_JITTER_PROPERTY_NAME_STR, false)) {
        return;
    }
    static const std::wstring jitterNames[3] = { GO_X_JITTER_PROPERTY_NAME_STR,
        GO_Y_JITTER_PROPERTY_NAME_STR, GO_Z_JITTER_PROPERTY_NAME_STR };
    static const std::wstring directionNames[3] = { GO_X_JITTER_DIRECTION_PROPERTY_NAME_STR,
        GO_Y_JITTER_DIRECTION_PROPERTY_NAME_STR, GO_Z_JITTER_DIRECTION_PROPERTY_NAME_STR };
    static const std::wstring widthNames[3] = { GO_X_JITTER_WIDTH_PROPERTY_NAME_STR,
        GO_Y_JITTER_WIDTH_PROPERTY_NAME_STR, GO_Z_JITTER_WIDTH_PROPERTY_NAME_STR };
    std::vector<double>* values[3] = { &xs, &ys, &zs };
    // the jittered axes, x then y then z, share one stream of draws
    std::vector<int> jittered;
    std::vector<bool> normals;
    for (int axis = 0; axis < 3; axis++) {
        const std::wstring mode = object->findStringProperty(jitterNames[axis]);
        if (!values[axis]->empty() && mode != GO_PROPERTY_VALUE_NONE_STR) {
            jittered.push_back(axis);
            normals.push_back(mode == L"randn");
        }
    }
    if (jittered.empty()) {
        return;
    }
    std::vector<std::vector<double>> draws = jitterDraws(xs.size(), normals);
    // the x and z offsets follow the density of y, the y offsets the density of x
    const std::vector<double> ys0(ys);
    const std::vector<double> xs0(xs);
    for (size_t k = 0; k < jittered.size(); k++) {
        const int axis = jittered[k];
        applyJitter(*values[axis], axis == 0 ? ys0 : xs0,
            object->findStringProperty(jitterNames[axis]),
            object->findStringProperty(directionNames[axis]),
            object->findScalarDoubleProperty(widthNames[axis]), draws[2 * k], draws[2 * k + 1]);
    }
}
//=============================================================================
bool
GOScatterSeries::jitterLimitMargins(
    GraphicsObject* object, int dimension, double& below, double& above)
{
    below = 0.;
    above = 0.;
    static const std::wstring jitterNames[3] = { GO_X_JITTER_PROPERTY_NAME_STR,
        GO_Y_JITTER_PROPERTY_NAME_STR, GO_Z_JITTER_PROPERTY_NAME_STR };
    static const std::wstring directionNames[3] = { GO_X_JITTER_DIRECTION_PROPERTY_NAME_STR,
        GO_Y_JITTER_DIRECTION_PROPERTY_NAME_STR, GO_Z_JITTER_DIRECTION_PROPERTY_NAME_STR };
    static const std::wstring widthNames[3] = { GO_X_JITTER_WIDTH_PROPERTY_NAME_STR,
        GO_Y_JITTER_WIDTH_PROPERTY_NAME_STR, GO_Z_JITTER_WIDTH_PROPERTY_NAME_STR };
    if (dimension < 0 || dimension > 2 || !object->findProperty(jitterNames[dimension], false)) {
        return false;
    }
    GOAxis* axis = object->getParentAxis();
    if ((axis && axis->isPolarAxes())
        || object->findStringProperty(jitterNames[dimension]) == GO_PROPERTY_VALUE_NONE_STR) {
        return false;
    }
    double half = std::abs(object->findScalarDoubleProperty(widthNames[dimension])) / 2.;
    if (!std::isfinite(half) || half == 0.) {
        return false;
    }
    std::wstring direction = object->findStringProperty(directionNames[dimension]);
    below = direction == L"positive" ? 0. : half;
    above = direction == L"negative" ? 0. : half;
    return true;
}
//=============================================================================
bool
GOScatterSeries::jitterPropertiesChanged(GraphicsObject* object)
{
    if (!object->findProperty(GO_X_JITTER_PROPERTY_NAME_STR, false)) {
        return false;
    }
    return object->hasChanged(std::vector<std::wstring> { GO_X_JITTER_PROPERTY_NAME_STR,
        GO_Y_JITTER_PROPERTY_NAME_STR, GO_Z_JITTER_PROPERTY_NAME_STR,
        GO_X_JITTER_DIRECTION_PROPERTY_NAME_STR, GO_Y_JITTER_DIRECTION_PROPERTY_NAME_STR,
        GO_Z_JITTER_DIRECTION_PROPERTY_NAME_STR, GO_X_JITTER_WIDTH_PROPERTY_NAME_STR,
        GO_Y_JITTER_WIDTH_PROPERTY_NAME_STR, GO_Z_JITTER_WIDTH_PROPERTY_NAME_STR });
}
//=============================================================================
std::wstring
GOScatterSeries::getType()
{
    return GO_PROPERTY_VALUE_SCATTER_STR;
}
//=============================================================================
wstringVector
GOScatterSeries::getVisibleFieldnames()
{
    wstringVector fieldnames = GraphicsObject::getVisibleFieldnames();
    // scatter / scatter3 / swarmchart / polarscatter share this class. RData/ThetaData and
    // the jitter properties are exposed only for a polar scatter. They stay reachable
    // through findProperty, which backs the polar-data machinery.
    GOAxis* axis = getParentAxis();
    const bool polar = axis && axis->isPolarAxes();
    if (!polar) {
        static const wstringVector cartesianHidden
            = { GO_R_DATA_PROPERTY_NAME_STR, GO_R_DATA_MODE_PROPERTY_NAME_STR,
                  GO_R_DATA_SOURCE_PROPERTY_NAME_STR, GO_R_JITTER_PROPERTY_NAME_STR,
                  GO_R_JITTER_DIRECTION_PROPERTY_NAME_STR, GO_R_JITTER_WIDTH_PROPERTY_NAME_STR,
                  GO_R_VARIABLE_PROPERTY_NAME_STR, GO_THETA_DATA_PROPERTY_NAME_STR,
                  GO_THETA_DATA_MODE_PROPERTY_NAME_STR, GO_THETA_DATA_SOURCE_PROPERTY_NAME_STR,
                  GO_THETA_JITTER_PROPERTY_NAME_STR, GO_THETA_JITTER_DIRECTION_PROPERTY_NAME_STR,
                  GO_THETA_JITTER_WIDTH_PROPERTY_NAME_STR, GO_THETA_VARIABLE_PROPERTY_NAME_STR };
        fieldnames.erase(std::remove_if(fieldnames.begin(), fieldnames.end(),
                             [](const std::wstring& name) {
                                 return std::find(
                                            cartesianHidden.begin(), cartesianHidden.end(), name)
                                     != cartesianHidden.end();
                             }),
            fieldnames.end());
    }
    // the jitter-width modes stay hidden for a polar series too
    static const wstringVector jitterModes = { GO_X_JITTER_WIDTH_MODE_PROPERTY_NAME_STR,
        GO_Y_JITTER_WIDTH_MODE_PROPERTY_NAME_STR, GO_Z_JITTER_WIDTH_MODE_PROPERTY_NAME_STR };
    fieldnames.erase(std::remove_if(fieldnames.begin(), fieldnames.end(),
                         [](const std::wstring& name) {
                             return std::find(jitterModes.begin(), jitterModes.end(), name)
                                 != jitterModes.end();
                         }),
        fieldnames.end());
    return fieldnames;
}
//=============================================================================
GOScatterSeries::GOScatterSeries()
{
    constructProperties();
    setupDefaults();
}
//=============================================================================
GOScatterSeries::~GOScatterSeries() { }
//=============================================================================
void
GOScatterSeries::constructProperties()
{
    registerProperty(new GOVectorProperty, GO_ALPHA_DATA_PROPERTY_NAME_STR);
    registerBaseProperties(this);
    registerStandardContainerProperties(this);
    registerBrushDataProperty(this);
    registerProperty(new GOArrayOfProperty, GO_C_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_C_DATA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_DISPLAY_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOSymbolProperty, GO_MARKER_PROPERTY_NAME_STR);
    registerProperty(new GOAutoFlatColorProperty, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarAlphaProperty, GO_MARKER_EDGE_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOAutoFlatColorProperty, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOScalarAlphaProperty, GO_MARKER_FACE_ALPHA_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_THETA_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_THETA_DATA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_THETA_DATA_SOURCE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_THETA_JITTER_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_THETA_JITTER_DIRECTION_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_THETA_JITTER_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_THETA_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_R_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_R_DATA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_R_DATA_SOURCE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_R_JITTER_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_R_JITTER_DIRECTION_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_R_JITTER_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOVariableProperty, GO_R_VARIABLE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_X_DATA_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_X_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_Y_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_Z_DATA_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_SIZE_DATA_PROPERTY_NAME_STR);
    registerCommonProperties(this);
    sortProperties();
}
//=============================================================================
void
GOScatterSeries::setupDefaults()
{
    setRestrictedStringDefault(GO_BEING_DELETED_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    std::vector<double> defaultColor = { 0, 0.4470, 0.7410 };
    ArrayOf cdata = ArrayOf::doubleRowVector(defaultColor);
    GOArrayOfProperty* hp = (GOArrayOfProperty*)findProperty(GO_C_DATA_PROPERTY_NAME_STR);
    hp->data(cdata);
    setRestrictedStringDefault(GO_C_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    setRestrictedStringDefault(GO_MARKER_PROPERTY_NAME_STR, L"o");

    setRestrictedStringColorDefault(
        GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FLAT_STR, -1, -1, -1);
    setRestrictedStringColorDefault(
        GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR, -1, -1, -1);

    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_THETA_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setRestrictedStringDefault(GO_R_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setStringDefault(GO_THETA_DATA_SOURCE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_R_DATA_SOURCE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_THETA_JITTER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR);
    setStringDefault(GO_THETA_JITTER_DIRECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTH_STR);
    setScalarDoubleDefault(GO_THETA_JITTER_WIDTH_PROPERTY_NAME_STR, 0.9);
    setStringDefault(GO_R_JITTER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NONE_STR);
    setStringDefault(GO_R_JITTER_DIRECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTH_STR);
    setScalarDoubleDefault(GO_R_JITTER_WIDTH_PROPERTY_NAME_STR, 0.9);
    setStringDefault(GO_THETA_VARIABLE_PROPERTY_NAME_STR, L"");
    setStringDefault(GO_R_VARIABLE_PROPERTY_NAME_STR, L"");
    setRestrictedStringDefault(GO_X_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
    setTwoVectorDefault(GO_X_DATA_PROPERTY_NAME_STR, 0, 1);
    setTwoVectorDefault(GO_Y_DATA_PROPERTY_NAME_STR, 0, 1);
    setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);

    std::vector<double> sizeDataDefault = { 36 };
    setVectorDoubleDefault(GO_SIZE_DATA_PROPERTY_NAME_STR, sizeDataDefault);

    GOScalarAlphaProperty* ea
        = static_cast<GOScalarAlphaProperty*>(findProperty(GO_MARKER_EDGE_ALPHA_PROPERTY_NAME_STR));
    ea->data(1.);
    GOScalarAlphaProperty* fa
        = static_cast<GOScalarAlphaProperty*>(findProperty(GO_MARKER_FACE_ALPHA_PROPERTY_NAME_STR));
    fa->data(1.);
    initializeCommonProperties(this);
}
//=============================================================================
void
GOScatterSeries::updateState()
{
    // On a polar axes the X and Y jitter are the theta and R jitter under another name.
    GOAxis* polarAxis = getParentAxis();
    if (polarAxis && polarAxis->isPolarAxes()) {
        static const std::vector<std::pair<std::wstring, std::wstring>> jitterAliases
            = { { GO_X_JITTER_PROPERTY_NAME_STR, GO_THETA_JITTER_PROPERTY_NAME_STR },
                  { GO_Y_JITTER_PROPERTY_NAME_STR, GO_R_JITTER_PROPERTY_NAME_STR },
                  { GO_X_JITTER_WIDTH_PROPERTY_NAME_STR, GO_THETA_JITTER_WIDTH_PROPERTY_NAME_STR },
                  { GO_Y_JITTER_WIDTH_PROPERTY_NAME_STR, GO_R_JITTER_WIDTH_PROPERTY_NAME_STR } };
        for (const auto& [cartesianName, polarName] : jitterAliases) {
            GOGenericProperty* cartesian = findProperty(cartesianName);
            GOGenericProperty* polar = findProperty(polarName);
            if (!cartesian || !polar) {
                continue;
            }
            if (hasChanged(polarName)) {
                cartesian->set(polar->get());
            } else if (hasChanged(cartesianName)) {
                polar->set(cartesian->get());
            }
            clearChanged({ cartesianName, polarName });
        }
    }
    if (hasChanged(GO_C_DATA_PROPERTY_NAME_STR)) {
        // Setting CData switches CDataMode to manual. scatter.m restores 'auto' when it
        // uses the color-order color.
        toManual(GO_C_DATA_MODE_PROPERTY_NAME_STR);
        clearChanged(GO_C_DATA_PROPERTY_NAME_STR);
        limitsDirty = true;
    }

    if (hasChanged(GO_X_DATA_PROPERTY_NAME_STR) || hasChanged(GO_Y_DATA_PROPERTY_NAME_STR)
        || hasChanged(GO_Z_DATA_PROPERTY_NAME_STR) || jitterPropertiesChanged(this)
        || hasChanged(GO_ALPHA_DATA_PROPERTY_NAME_STR)) {
        limitsDirty = true;
    }
    // X is handled by the auto-index generation below.
    if (hasChanged(GO_Y_DATA_PROPERTY_NAME_STR) && !hasChanged(GO_Y_DATA_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_Y_DATA_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Z_DATA_PROPERTY_NAME_STR) && !hasChanged(GO_Z_DATA_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_Z_DATA_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_X_JITTER_WIDTH_PROPERTY_NAME_STR)
        && !hasChanged(GO_X_JITTER_WIDTH_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_X_JITTER_WIDTH_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Y_JITTER_WIDTH_PROPERTY_NAME_STR)
        && !hasChanged(GO_Y_JITTER_WIDTH_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_Y_JITTER_WIDTH_MODE_PROPERTY_NAME_STR);
    }
    if (hasChanged(GO_Z_JITTER_WIDTH_PROPERTY_NAME_STR)
        && !hasChanged(GO_Z_JITTER_WIDTH_MODE_PROPERTY_NAME_STR)) {
        toManual(GO_Z_JITTER_WIDTH_MODE_PROPERTY_NAME_STR);
    }
    std::vector<double> xs(findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR));
    std::vector<double> ys(findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR));
    if (isAuto(GO_X_DATA_MODE_PROPERTY_NAME_STR)) {
        xs.clear();
        xs.resize(ys.size());
        OMP_PARALLEL_FOR_LOOP(ys.size())
        for (ompIndexType i = 0; i < (ompIndexType)ys.size(); i++) {
            xs[i] = (i + 1.0);
        }
    }
    GOVectorProperty* sp
        = static_cast<GOVectorProperty*>(findProperty(GO_X_DATA_PROPERTY_NAME_STR));
    sp->data(xs);
}
//=============================================================================
void
GOScatterSeries::paintMe(RenderInterface& gc)
{
    if (stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        return;
    }

    double width(findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR));
    gc.lineWidth(width);

    ArrayOf cdata(findArrayOfProperty(GO_C_DATA_PROPERTY_NAME_STR));
    cdata.promoteType(NLS_DOUBLE);

    std::vector<double> xs(findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR));
    std::vector<double> ys(findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR));
    std::vector<double> zs(findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR));

    if (zs.empty()) {
        zs.resize(xs.size(), 0.0);
    }
    if (!((xs.size() == ys.size()) && (ys.size() == zs.size()))) {
        return;
    }
    applyJitterProperties(this, xs, ys, zs);
    std::vector<double> mxs, mys, mzs;
    GOAxis* parent = static_cast<GOAxis*>(getParentAxis());
    if (parent) {
        parent->reMap(xs, ys, zs, mxs, mys, mzs);
    }
    if (!parent || mxs.empty()) {
        return;
    }

    GOScalarAlphaProperty* ea
        = static_cast<GOScalarAlphaProperty*>(findProperty(GO_MARKER_EDGE_ALPHA_PROPERTY_NAME_STR));
    GOScalarAlphaProperty* fa
        = static_cast<GOScalarAlphaProperty*>(findProperty(GO_MARKER_FACE_ALPHA_PROPERTY_NAME_STR));
    bool isEdgeAlphaFlat = ea->isFlat();
    bool isFaceAlphaFlat = fa->isFlat();
    GOAutoFlatColorProperty* ec = static_cast<GOAutoFlatColorProperty*>(
        findProperty(GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR));
    GOAutoFlatColorProperty* fc = static_cast<GOAutoFlatColorProperty*>(
        findProperty(GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR));
    std::vector<double> alphaData(findVectorDoubleProperty(GO_ALPHA_DATA_PROPERTY_NAME_STR));
    RenderInterface::SymbolType typ
        = StringToSymbol(findStringProperty(GO_MARKER_PROPERTY_NAME_STR));

    std::vector<double> sizeData(findVectorDoubleProperty(GO_SIZE_DATA_PROPERTY_NAME_STR));
    if ((typ != RenderInterface::None) || ec->isEqual(GO_PROPERTY_VALUE_NONE_STR)
        || fc->isEqual(GO_PROPERTY_VALUE_NONE_STR)) {
        std::vector<double> uc;
        std::vector<double> vc;
        std::vector<double> dc;
        std::vector<size_t> sourceIndices;
        uc.reserve(mxs.size());
        vc.reserve(mxs.size());
        dc.reserve(mxs.size());
        sourceIndices.reserve(mxs.size());
        for (size_t i = 0; i < mxs.size(); i++) {
            double u, v, d;
            bool clipped;
            // The clip-space z lets an opaque surface occlude markers behind it.
            gc.toPixels(mxs[i], mys[i], mzs[i], u, v, d, clipped);
            if (!clipped) {
                uc.push_back(u);
                vc.push_back(v);
                dc.push_back(d);
                sourceIndices.push_back(i);
            }
        }
        std::vector<double> colorMapData;
        GOColorVectorProperty* colorMap = static_cast<GOColorVectorProperty*>(
            parent->findProperty(GO_COLOR_MAP_PROPERTY_NAME_STR));
        if (colorMap) {
            colorMapData = colorMap->data();
        }
        std::vector<double> clim(parent->findVectorDoubleProperty(GO_C_LIM_PROPERTY_NAME_STR));
        const bool logScale = AxisColorScaleIsLog(parent);

        // brushed markers take the brush color, on their edge and on their face
        const std::vector<bool> brushed = brushedPoints(this, mxs.size());
        const std::vector<double> brush = brushColor(this);
        std::vector<std::vector<double>> edgeColors;
        std::vector<std::vector<double>> faceColors;
        std::vector<double> markerSizes;
        edgeColors.reserve(uc.size());
        faceColors.reserve(uc.size());
        markerSizes.reserve(uc.size());
        for (size_t k = 0; k < uc.size(); k++) {
            size_t pointIndex = sourceIndices[k];
            double sze = sizeDataAt(sizeData, pointIndex);
            markerSizes.push_back(std::sqrt(std::max(0., sze)));
            std::vector<double> edgeColor = ec->colorSpec();
            std::vector<double> faceColor = fc->colorSpec();
            std::vector<double> CdataVector
                = MarkerCDataColor(cdata, mxs.size(), pointIndex, colorMapData, clim, logScale);

            if (ec->isEqual(GO_PROPERTY_VALUE_FLAT_STR)) {
                edgeColor = CdataVector;
            }
            if (fc->isEqual(GO_PROPERTY_VALUE_FLAT_STR)) {
                faceColor = CdataVector;
            }
            ensureColorSpec(edgeColor);
            ensureColorSpec(faceColor);
            appendAlpha(edgeColor, alphaData, isEdgeAlphaFlat, ea->data(), pointIndex);
            appendAlpha(faceColor, alphaData, isFaceAlphaFlat, fa->data(), pointIndex);
            brushMarkerColors(brushed, pointIndex, brush, edgeColor, faceColor);
            edgeColors.push_back(edgeColor);
            faceColors.push_back(faceColor);
        }

        // Scene v2: a 3D scatter inside a captured axes bakes its markers into
        // rotatable geometry, so they orbit with the box instead of staying flat.
        if (gc.axes3dCaptureActive()) {
            std::vector<double> markerPos;
            std::vector<double> markerRadii;
            std::vector<double> markerRgba;
            markerPos.reserve(uc.size() * 3);
            markerRadii.reserve(uc.size());
            markerRgba.reserve(uc.size() * 4);
            for (size_t k = 0; k < uc.size(); k++) {
                size_t pointIndex = sourceIndices[k];
                markerPos.push_back(mxs[pointIndex]);
                markerPos.push_back(mys[pointIndex]);
                markerPos.push_back(mzs[pointIndex]);
                markerRadii.push_back(markerSizes[k]);
                const std::vector<double>& c = (!faceColors[k].empty() && faceColors[k][0] != -1)
                    ? faceColors[k]
                    : edgeColors[k];
                for (int j = 0; j < 4; j++) {
                    markerRgba.push_back(j < static_cast<int>(c.size()) ? c[j] : 1.0);
                }
            }
            if (gc.axes3dAddMarkers(markerPos, markerRadii, markerRgba)) {
                return;
            }
        }
        gc.setupDirectDraw();

        // Batched fast path: the marker set becomes one "points" primitive (RenderWeb), so a
        // large scatter animates from a compact display list. A backend that cannot batch
        // (Qt/OpenGL) returns false and the per-point loop below runs. A 'none' edge/face
        // (the -1 sentinel) is passed as an empty array.
        const bool edgeDrawable = !edgeColors.empty() && edgeColors.front()[0] != -1;
        const bool faceDrawable = !faceColors.empty() && faceColors.front()[0] != -1;
        std::vector<double> edgeFlat;
        std::vector<double> faceFlat;
        if (edgeDrawable) {
            edgeFlat.reserve(edgeColors.size() * 4);
            for (const std::vector<double>& c : edgeColors) {
                for (int k = 0; k < 4; k++) {
                    edgeFlat.push_back(k < static_cast<int>(c.size()) ? c[k] : 1.0);
                }
            }
        }
        if (faceDrawable) {
            faceFlat.reserve(faceColors.size() * 4);
            for (const std::vector<double>& c : faceColors) {
                for (int k = 0; k < 4; k++) {
                    faceFlat.push_back(k < static_cast<int>(c.size()) ? c[k] : 1.0);
                }
            }
        }
        if (DrawSymbolBatch(gc, typ, uc, vc, markerSizes, edgeFlat, faceFlat, width, dc)) {
            gc.releaseDirectDraw();
            return;
        }

        for (size_t i = 0; i < uc.size(); i++) {
            DrawSymbol(
                gc, typ, uc[i], vc[i], 0, markerSizes[i], edgeColors[i], faceColors[i], width);
        }
        gc.releaseDirectDraw();
    }
}
//=============================================================================
std::vector<double>
GOScatterSeries::getLimits()
{
    if (!limitsDirty) {
        return limits;
    }
    std::vector<double> xs(findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR));
    std::vector<double> ys(findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR));
    std::vector<double> zs(findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR));
    limits.resize(0);
    limits.reserve(12);
    appendPointsExtent(limits, xs, ys, zs);
    // the jittered points stay inside the automatic limits
    for (int dimension = 0; dimension < 3 && limits.size() >= 6; dimension++) {
        double below = 0.;
        double above = 0.;
        if (jitterLimitMargins(this, dimension, below, above)) {
            limits[2 * dimension] -= below;
            limits[2 * dimension + 1] += above;
        }
    }
    // A color-mapped scatter drives CLim like surface/patch CData. True-color CData does not.
    ArrayOf cdata(findArrayOfProperty(GO_C_DATA_PROPERTY_NAME_STR));
    double cmin = 0.;
    double cmax = 0.;
    mappedCDataRange(cdata, xs.size(), cmin, cmax);
    limits.push_back(cmin);
    limits.push_back(cmax);
    // the axes keeps this range for ALim only while a marker alpha is 'flat'
    std::vector<double> alphaData(findVectorDoubleProperty(GO_ALPHA_DATA_PROPERTY_NAME_STR));
    if (!alphaData.empty()) {
        const auto range = std::minmax_element(alphaData.begin(), alphaData.end());
        limits.push_back(*range.first);
        limits.push_back(*range.second);
    } else {
        limits.push_back(0);
        limits.push_back(0);
    }
    limitsDirty = false;
    return limits;
}
//=============================================================================
std::vector<double>
GOScatterSeries::getLimitsInRange(
    const std::vector<double>& box, const std::array<bool, 3>& logScale)
{
    std::vector<double> full(getLimits());
    if (full.empty()) {
        return full;
    }
    std::vector<double> xs(findVectorDoubleProperty(GO_X_DATA_PROPERTY_NAME_STR));
    std::vector<double> ys(findVectorDoubleProperty(GO_Y_DATA_PROPERTY_NAME_STR));
    std::vector<double> zs(findVectorDoubleProperty(GO_Z_DATA_PROPERTY_NAME_STR));
    LimitsRange range(box, logScale);
    LimitsInRangeAccumulator visible(range);
    visible.addPoints(xs, ys, zs);
    return visible.result(full);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
