//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOBrushData.hpp"
#include "GOArea.hpp"
#include "GOLimitsInRange.hpp"
#include "GOAxisDataMap.hpp"
#include "GORestrictedStringColorProperty.hpp"
#include "GOChartDecorators.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOSeriesIndexProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static void
addPropertyIfMissing(GraphicsObject* go, GOGenericProperty* property, const std::wstring& name)
{
    if (go->haveProperty(name) && !go->isReferenceHiddenExtra(name)) {
        delete property;
        return;
    }
    go->registerProperty(property, name);
}
//=============================================================================
GOArea::GOArea() : GOPatch()
{
    addPropertyIfMissing(this, new GOLazyDecoratorProperty(GODecoratorKind::Baseline),
        GO_BASE_LINE_PROPERTY_NAME_STR);
    addPropertyIfMissing(this, new GOScalarProperty, GO_BASE_VALUE_PROPERTY_NAME_STR);
    registerBrushDataProperty(this);
    addPropertyIfMissing(this, new GOLazyDecoratorProperty(GODecoratorKind::DataTipTemplate),
        GO_DATA_TIP_TEMPLATE_PROPERTY_NAME_STR);
    // listed by get on an area, unlike on a patch
    setPropertyVisible(GO_DATA_TIP_TEMPLATE_PROPERTY_NAME_STR, true);
    addPropertyIfMissing(this, new GOAutoManualProperty, GO_FACE_COLOR_MODE_PROPERTY_NAME_STR);
    addPropertyIfMissing(this, new GOOnOffProperty, GO_SHOW_BASE_LINE_PROPERTY_NAME_STR);
    addPropertyIfMissing(this, new GOStringProperty, GO_X_DATA_SOURCE_PROPERTY_NAME_STR);
    addPropertyIfMissing(this, new GOStringProperty, GO_Y_DATA_SOURCE_PROPERTY_NAME_STR);
    if (!haveProperty(GO_RENDERER_STATE_PROPERTY_NAME_STR)) {
        registerProperty(new GOArrayOfProperty, GO_RENDERER_STATE_PROPERTY_NAME_STR, true, false);
    }
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AREA_STR);
    setScalarDoubleDefault(GO_BASE_VALUE_PROPERTY_NAME_STR, 0);
    setRestrictedStringDefault(GO_FACE_COLOR_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_SHOW_BASE_LINE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setStringDefault(GO_X_DATA_SOURCE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    setStringDefault(GO_Y_DATA_SOURCE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_EMPTY_STR);
    sortProperties();
}
//=============================================================================
GOArea::~GOArea() = default;
//=============================================================================
void
GOArea::updateState()
{
    // 'flat' face or edge colors map the series index through the colormap.
    bool flat = stringCheck(GO_FACE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FLAT_STR)
        || stringCheck(GO_EDGE_COLOR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_FLAT_STR);
    if (flat
        && stringCheck(GO_FACE_VERTEX_C_DATA_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR)) {
        auto* seriesIndex = dynamic_cast<GOSeriesIndexProperty*>(
            findProperty(GO_SERIES_INDEX_PROPERTY_NAME_STR, false));
        double index = (seriesIndex && !seriesIndex->isNone()) ? seriesIndex->value() : 1.;
        static_cast<GOArrayOfProperty*>(findProperty(GO_FACE_VERTEX_C_DATA_PROPERTY_NAME_STR))
            ->data(ArrayOf::doubleScalar(index));
        // The hidden CData reads back the same series index.
        auto* cdata
            = dynamic_cast<GOArrayOfProperty*>(findProperty(GO_C_DATA_PROPERTY_NAME_STR, false));
        if (cdata) {
            cdata->data(ArrayOf::doubleScalar(index));
        }
    }
    GOPatch::updateState();
}
//=============================================================================
std::wstring
GOArea::getType()
{
    return GO_PROPERTY_VALUE_AREA_STR;
}
//=============================================================================
std::vector<double>
GOArea::getLimitsInRange(const std::vector<double>& box, const std::array<bool, 3>& logScale)
{
    // Area vertices (data and baseline) count when inside the range, without clipping.
    std::vector<double> full(getLimits());
    if (full.empty()) {
        return full;
    }
    ArrayOf vertices(findArrayOfProperty(GO_VERTICES_PROPERTY_NAME_STR));
    vertices.promoteType(NLS_DOUBLE);
    indexType n = vertices.rows();
    if (n == 0 || vertices.dataPointer() == nullptr) {
        return {};
    }
    indexType nDims = vertices.columns();
    const double* p = (const double*)vertices.dataPointer();
    std::vector<double> xs(p, p + n);
    std::vector<double> ys
        = (nDims > 1) ? std::vector<double>(p + n, p + 2 * n) : std::vector<double>(n, 0.);
    std::vector<double> zs;
    if (nDims > 2) {
        zs.assign(p + 2 * n, p + 3 * n);
    }
    LimitsRange range(box, logScale);
    LimitsInRangeAccumulator visible(range);
    visible.addPoints(xs, ys, zs);
    return visible.result(full);
}
//=============================================================================
void
GOArea::paintMe(RenderInterface& gc)
{
    GOPatch::paintMe(gc);
    if (!stringCheck(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR)) {
        paintBrushedFill(gc);
    }
}
//=============================================================================
void
GOArea::paintBrushedFill(RenderInterface& gc)
{
    // The vertices run along the top of the area, then back along its bottom: the
    // span between two brushed points is filled in the brush color, the outline drawn
    // again over it.
    ArrayOf vertices(findArrayOfProperty(GO_VERTICES_PROPERTY_NAME_STR));
    if (vertices.isEmpty() || vertices.columns() < 2 || vertices.rows() % 2 != 0) {
        return;
    }
    const size_t count = static_cast<size_t>(vertices.rows()) / 2;
    const std::vector<bool> brushed = brushedPoints(this, count);
    if (brushed.empty()) {
        return;
    }
    vertices.promoteType(NLS_DOUBLE);
    const double* data = static_cast<const double*>(vertices.dataPointer());
    const size_t rows = static_cast<size_t>(vertices.rows());
    const bool hasZ = vertices.columns() > 2;
    const GOAxisDataMap dataMap(getParentAxis());
    auto vertex = [&](size_t row) {
        return point(dataMap.map(0, data[row]), dataMap.map(1, data[row + rows]),
            dataMap.map(2, hasZ ? data[row + 2 * rows] : 0.));
    };
    const std::vector<double> brush = brushColor(this);
    FaceList fills;
    for (size_t k = 0; k + 1 < count; ++k) {
        if (!brushed[k] || !brushed[k + 1]) {
            continue;
        }
        Face face;
        face.vertices = { vertex(k), vertex(k + 1), vertex(rows - 2 - k), vertex(rows - 1 - k) };
        face.FaceColorMode = ColorMode::ColorSpec;
        face.FaceColor = RGBAColorData(brush[0], brush[1], brush[2], 1.);
        face.EdgeColorMode = ColorMode::None;
        fills.push_back(std::move(face));
    }
    if (fills.empty()) {
        return;
    }
    PatchRenderOptions options;
    options.lineWidth = findScalarDoubleProperty(GO_LINE_WIDTH_PROPERTY_NAME_STR);
    options.lineStyle = findStringProperty(GO_LINE_STYLE_PROPERTY_NAME_STR);
    gc.drawPatch(fills, options);
    auto* edge = dynamic_cast<GORestrictedStringColorProperty*>(
        findProperty(GO_EDGE_COLOR_PROPERTY_NAME_STR, false));
    std::vector<double> edgeColor = edge ? edge->colorSpec() : std::vector<double>();
    if (edgeColor.size() < 3 || edgeColor[0] < 0
        || options.lineStyle == GO_PROPERTY_VALUE_NONE_STR) {
        return;
    }
    // a closed polyline: an edge-only patch would hide the fill under its faces
    std::vector<double> xs;
    std::vector<double> ys;
    std::vector<double> zs;
    for (size_t row = 0; row <= rows; ++row) {
        const point p = vertex(row % rows);
        xs.push_back(p.x);
        ys.push_back(p.y);
        zs.push_back(p.z);
    }
    gc.color({ edgeColor[0], edgeColor[1], edgeColor[2] });
    gc.lineWidth(options.lineWidth);
    gc.setLineStyle(options.lineStyle);
    gc.lineSeries(xs, ys, zs);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
