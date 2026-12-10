//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <cmath>
#include "GOBrushData.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOColorProperty.hpp"
#include "RenderHelpers.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// the band and the disc of a brushed line, measured on the reference rendering at 96
// pixels per inch: 6 points wide, the brush color at a fifth of its strength
static constexpr double BAND_WIDTH_POINTS = 6.0;
static constexpr double BAND_ALPHA = 0.2;
//=============================================================================
namespace {
    class GOBrushDataProperty : public GOArrayOfProperty
    {
    public:
        void
        set(ArrayOf arg) override
        {
            if (!arg.isNumeric() || arg.isSparse()) {
                Error(L"Nelson:graphics:invalidBrushData",
                    L"BrushData must be a numeric array (a nonzero element brushes a point).");
            }
            GOArrayOfProperty::set(arg);
        }
    };
}
//=============================================================================
void
registerBrushDataProperty(GraphicsObject* go)
{
    if (!go->haveProperty(GO_BRUSH_DATA_PROPERTY_NAME_STR)) {
        // hidden, as in the reference: get and set only, not listed by properties
        go->registerProperty(new GOBrushDataProperty, GO_BRUSH_DATA_PROPERTY_NAME_STR, true, false);
    }
    if (!go->haveProperty(GO_BRUSH_COLOR_PROPERTY_NAME_STR)) {
        auto* color = new GOColorProperty;
        color->data({ 1., 0., 0. });
        go->registerProperty(color, GO_BRUSH_COLOR_PROPERTY_NAME_STR, true, false);
    }
}
//=============================================================================
std::vector<bool>
brushedPoints(GraphicsObject* go, size_t count)
{
    auto* property = dynamic_cast<GOArrayOfProperty*>(
        go->findProperty(GO_BRUSH_DATA_PROPERTY_NAME_STR, false));
    if (property == nullptr || count == 0) {
        return {};
    }
    ArrayOf values(property->data());
    if (values.isEmpty() || !values.isNumeric()) {
        return {};
    }
    values.promoteType(NLS_DOUBLE);
    const double* data = static_cast<const double*>(values.dataPointer());
    const size_t n = std::min(count, static_cast<size_t>(values.elementCount()));
    std::vector<bool> brushed(count, false);
    bool any = false;
    for (size_t k = 0; k < n; ++k) {
        brushed[k] = data[k] != 0. && !std::isnan(data[k]);
        any = any || brushed[k];
    }
    if (!any) {
        return {};
    }
    return brushed;
}
//=============================================================================
std::vector<double>
brushColor(GraphicsObject* go)
{
    auto* property
        = dynamic_cast<GOColorProperty*>(go->findProperty(GO_BRUSH_COLOR_PROPERTY_NAME_STR, false));
    if (property == nullptr || property->data().size() < 3) {
        return { 1., 0., 0. };
    }
    return property->data();
}
//=============================================================================
void
brushMarkerColors(const std::vector<bool>& brushed, size_t index, const std::vector<double>& color,
    std::vector<double>& edgeColor, std::vector<double>& faceColor)
{
    if (index >= brushed.size() || !brushed[index] || color.size() < 3) {
        return;
    }
    for (std::vector<double>* marker : { &edgeColor, &faceColor }) {
        if (marker->size() >= 3 && (*marker)[0] != -1) {
            std::copy(color.begin(), color.begin() + 3, marker->begin());
            if (marker->size() > 3) {
                (*marker)[3] = 1.;
            }
        }
    }
}
//=============================================================================
void
paintBrushedLine(RenderInterface& gc, const std::vector<bool>& brushed,
    const std::vector<double>& color, const std::vector<double>& mxs,
    const std::vector<double>& mys, const std::vector<double>& mzs)
{
    const size_t n = std::min({ brushed.size(), mxs.size(), mys.size(), mzs.size() });
    auto drawn = [&](size_t k) {
        return brushed[k] && std::isfinite(mxs[k]) && std::isfinite(mys[k])
            && std::isfinite(mzs[k]);
    };
    std::vector<double> band(color.begin(), color.begin() + 3);
    band.push_back(BAND_ALPHA);
    // one polyline for every run, NaN between runs; a disc at both ends of a run and on
    // a point alone, the band covering the points inside a run
    const double gap = std::nan("");
    std::vector<double> runX;
    std::vector<double> runY;
    std::vector<double> runZ;
    std::vector<double> discX;
    std::vector<double> discY;
    std::vector<double> discZ;
    auto addDisc = [&](size_t i) {
        discX.push_back(mxs[i]);
        discY.push_back(mys[i]);
        discZ.push_back(mzs[i]);
    };
    size_t k = 0;
    while (k < n) {
        if (!drawn(k)) {
            ++k;
            continue;
        }
        size_t end = k;
        while (end + 1 < n && drawn(end + 1)) {
            ++end;
        }
        addDisc(k);
        if (end > k) {
            addDisc(end);
            if (!runX.empty()) {
                runX.push_back(gap);
                runY.push_back(gap);
                runZ.push_back(gap);
            }
            runX.insert(runX.end(), mxs.begin() + k, mxs.begin() + end + 1);
            runY.insert(runY.end(), mys.begin() + k, mys.begin() + end + 1);
            runZ.insert(runZ.end(), mzs.begin() + k, mzs.begin() + end + 1);
        }
        k = end + 1;
    }
    if (!runX.empty()) {
        gc.lineWidth(BAND_WIDTH_POINTS);
        gc.setLineStyle(L"-");
        gc.color(band);
        gc.lineSeries(runX, runY, runZ);
    }
    if (!discX.empty()) {
        DrawMarkersAtPoints(gc, RenderInterface::Circle, discX, discY, discZ, BAND_WIDTH_POINTS,
            { -1, -1, -1 }, band, 0.5);
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
