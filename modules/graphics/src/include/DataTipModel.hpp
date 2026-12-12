//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#pragma once
//=============================================================================
#include <string>
#include <utility>
#include <vector>
#include "nlsGraphics_exports.h"
#include "GraphicsObject.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
// The points of a series a data tip can sit on, one entry per point: the data
// coordinates (a grid of surface data is expanded column by column), and for a
// polar series its theta and r data beside the coordinates it is drawn at.
struct DataTipPoints
{
    std::vector<double> xs;
    std::vector<double> ys;
    std::vector<double> zs;
    std::vector<double> thetas;
    std::vector<double> radii;
    bool polar = false;
    // the series has Z data of its own
    bool threeD = false;
};
//=============================================================================
NLSGRAPHICS_IMPEXP bool
supportsDataTips(GraphicsObject* series);
//=============================================================================
NLSGRAPHICS_IMPEXP bool
dataTipPoints(GraphicsObject* series, DataTipPoints& points);
//=============================================================================
// The points of the series, kept between calls while its vector data are unchanged;
// nullptr when it has none. The caller may change a value for a moment, and puts it back.
NLSGRAPHICS_IMPEXP DataTipPoints*
sharedDataTipPoints(GraphicsObject* series);
// Called when a series is deleted: a new one at the same address is read afresh.
NLSGRAPHICS_IMPEXP void
forgetSharedDataTipPoints(GraphicsObject* series);
//=============================================================================
// A value in a data tip row Format: 'auto' (six significant digits, written in
// full past the exponent of 'g' for large values), 'usd', 'eur', 'gbp', 'jpy',
// 'percentage', 'degrees' or a format with one numeric conversion.
NLSGRAPHICS_IMPEXP std::string
formatDataTipValue(double value, const std::string& format);
//=============================================================================
// Label and text of the rows of a data tip at point index (0-based): the rows set
// on the DataTipTemplate of the series (customRows true), else its default rows.
// xs, ys and zs give the X/Y/Z values the XData, YData and ZData rows read.
using DataTipRowText = std::pair<std::wstring, std::wstring>;
NLSGRAPHICS_IMPEXP std::vector<DataTipRowText>
dataTipRowTexts(GraphicsObject* series, size_t index, const std::vector<double>& xs,
    const std::vector<double>& ys, const std::vector<double>& zs, bool& customRows);
//=============================================================================
// The rows a data tip of a series shows until its DataTipTemplate is given rows of its
// own: label and the data they read, a data property name or a name of the chart.
NLSGRAPHICS_IMPEXP std::vector<std::pair<std::wstring, std::wstring>>
defaultDataTipRowSpecs(GraphicsObject* series);
//=============================================================================
// The DataTipTemplate of a series, if it has one.
NLSGRAPHICS_IMPEXP GraphicsObject*
dataTipTemplateOf(GraphicsObject* series);
// The centers of the columns and of the rows of the pixels of an image.
NLSGRAPHICS_IMPEXP bool
imagePixelCenters(GraphicsObject* image, std::vector<double>& columns, std::vector<double>& rows);
// The rows of a tip on pixel `index` (column by column) of an image, at center (x, y).
NLSGRAPHICS_IMPEXP std::vector<DataTipRowText>
imageDataTipRowTexts(GraphicsObject* image, size_t index, double x, double y);
//=============================================================================
} // namespace Nelson
//=============================================================================
