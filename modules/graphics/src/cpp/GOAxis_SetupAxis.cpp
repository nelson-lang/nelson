//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// GOAxis axis setup, coordinate flip and font update methods.
// Split out of GOAxis.cpp to reduce that translation unit. Behaviour is
// unchanged: these are the same GOAxis member definitions, moved verbatim.
//=============================================================================
#include <algorithm>
#include <array>
#include <chrono>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <fstream>
#include <iomanip>
#include <math.h>
#include <sstream>
#include <unordered_set>
#include "nlsBuildConfig.h"
#include "GOFontSpecHelpers.hpp"
#include "GOChartDecorators.hpp"
#include "omp_for_loop.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOAxesToolbar.hpp"
#include "GOAxis.hpp"
#include "GOFigureHost.hpp"
#include "RenderWeb.hpp"
#include "GOPositionHelpers.hpp"
#include "GOUIComponentUnits.hpp"
#include "GOAxisHelpers.hpp"
#include "GOSurfaceScale.hpp"
#include "GOPositionProperty.hpp"
#include "GOAlignVertProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOInOutProperty.hpp"
#include "GOProjectionModeProperty.hpp"
#include "GONextPlotModeProperty.hpp"
#include "GOLinearLogProperty.hpp"
#include "GOLineStyleOrderProperty.hpp"
#include "GONormalReverseProperty.hpp"
#include "GOLeftRightProperty.hpp"
#include "GOTopBottomProperty.hpp"
#include "GOLineStyleProperty.hpp"
#include "GOFontWeightProperty.hpp"
#include "GOFontUnitsProperty.hpp"
#include "GORestrictedStringProperty.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOColorVectorProperty.hpp"
#include "GOColorProperty.hpp"
#include "GOCategoricalVectorProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOVectorSixDoubleProperty.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOVectorThreeDoubleProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "RenderHelpers.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOScalarPositiveIntegerValueProperty.hpp"
#include "GOTextInterpreterProperty.hpp"
#include "GOList.hpp"
#include "GOFigure.hpp"
#include "GOText.hpp"
#include "GORuler.hpp"
#include "GOHelpers.hpp"
#include "GOUIAxes.hpp"
#include "GORoot.hpp"
#include "GOAxesLayoutManager.hpp"
#include "GOLayoutOptions.hpp"
#include "RenderHelpers.hpp"
#include "characters_encoding.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "TexToUnicode.hpp"
#include "GOCallbackProperty.hpp"
#include "GOBusyActionProperty.hpp"
#include "GOCommonProperties.hpp"
#include "UnitsConversionHelpers.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
void
GOAxis::setupAxis(RenderInterface& gc)
{
    std::vector<double> limits(getAxisLimits());
    computeAxisEdges(gc, limits);
    double x1, y1, x2, y2;
    gc.toPixels(limits[0], x1pos[1], x1pos[2], x1, y1);
    gc.toPixels(limits[1], x1pos[1], x1pos[2], x2, y2);
    xvisible = (fabs(x1 - x2) > 2) || (fabs(y1 - y2) > 2);
    gc.toPixels(y1pos[0], limits[2], y1pos[2], x1, y1);
    gc.toPixels(y1pos[0], limits[3], y1pos[2], x2, y2);
    yvisible = (fabs(x1 - x2) > 2) || (fabs(y1 - y2) > 2);
    gc.toPixels(z1pos[0], z1pos[1], limits[4], x1, y1);
    gc.toPixels(z1pos[0], z1pos[1], limits[5], x2, y2);
    zvisible = (fabs(x1 - x2) > 2) || (fabs(y1 - y2) > 2);
}
//=============================================================================
void
GOAxis::computeAxisEdges(RenderInterface& gc, const std::vector<double>& limits)
{
    std::vector<double> model;
    gc.getModelviewMatrix(model);
    // A view along a data axis or a level view leaves a zero sign: it resolves as for a slightly
    // larger azimuth or elevation.
    double m2 = model[2];
    double m6 = model[6];
    double m10 = model[10];
    const double tie = 1e-9 * std::max({ std::fabs(m2), std::fabs(m6), std::fabs(m10) });
    const bool perspective
        = stringCheck(GO_PROJECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PERSPECTIVE_STR);
    if (!is2D() && std::fabs(m2) <= tie && std::fabs(m6) <= tie) {
        // Straight down or up, a turned box puts its rulers where a camera tipped a little
        // towards the bottom of the screen does: the eye leans away from the up vector.
        const std::vector<double> up
            = findVectorDoubleProperty(GO_CAMERA_UP_VECTOR_PROPERTY_NAME_STR);
        const std::vector<double> aspect
            = findVectorDoubleProperty(GO_DATA_ASPECT_RATIO_PROPERTY_NAME_STR);
        if (up.size() >= 2 && aspect.size() >= 2 && aspect[0] > 0 && aspect[1] > 0) {
            const double ux = up[0] / aspect[0];
            const double uy = up[1] / aspect[1];
            const double length = std::hypot(ux, uy);
            if (length > 0 && std::isfinite(length)) {
                const double lean = m10 < 0 ? 1. : -1.;
                m2 = lean * ux / length;
                m6 = lean * uy / length;
                // on a quarter turn, the ruler seen along the screen goes on the left; past it,
                // a ruler may go to the other side: the sign of m2 places the y ruler, the one
                // of m6 the x ruler
                const bool xLevel = std::fabs(m2) <= 1e-9;
                const bool xUpright = !xLevel && std::fabs(m6) <= 1e-9;
                if (xLevel) {
                    m2 = -lean * m6;
                } else if (xUpright) {
                    m6 = lean * m2;
                }
                if (xLevel || xUpright) {
                    bool levelSwapped = false;
                    bool uprightSwapped = false;
                    quarterTurnRulerSides(levelSwapped, uprightSwapped);
                    if (xLevel ? levelSwapped : uprightSwapped) {
                        m6 = -m6;
                    }
                    if (xLevel ? uprightSwapped : levelSwapped) {
                        m2 = -m2;
                    }
                }
            }
        }
    }
    if (!is2D() && (std::fabs(m2) > tie || std::fabs(m6) > tie)) {
        if (std::fabs(m10) <= tie) {
            m10 = 1.;
        }
        if (m10 > 0. && std::fabs(m2) <= tie) {
            m2 = -m6;
        } else if (m10 > 0. && std::fabs(m6) <= tie) {
            m6 = m2;
        }
    }
    auto flipXValue = [&limits](double t) { return t == limits[0] ? limits[1] : limits[0]; };
    auto flipYValue = [&limits](double t) { return t == limits[2] ? limits[3] : limits[2]; };
    auto flipZValue = [&limits](double t) { return t == limits[4] ? limits[5] : limits[4]; };
    const bool xAtOrigin
        = stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ORIGIN_STR);
    const bool yAtOrigin
        = stringCheck(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ORIGIN_STR);
    if (xAtOrigin
        || (static_cast<GOTopBottomProperty*>(findProperty(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR)))
            ->isEqual(GO_PROPERTY_VALUE_BOTTOM_STR)) {
        x1pos[2] = limits[4];
    } else {
        x1pos[2] = limits[5];
    }
    if (yAtOrigin
        || (static_cast<GOLeftRightProperty*>(findProperty(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR)))
            ->isEqual(GO_PROPERTY_VALUE_LEFT_STR)) {
        y1pos[2] = limits[4];
    } else {
        y1pos[2] = limits[5];
    }
    if ((m10 > 0) && (m6 > 0)) {
        if (x1pos[2] == limits[4]) {
            x1pos[1] = limits[3];
        } else {
            x1pos[1] = limits[2];
        }
    } else if ((m10 > 0) && (m6 <= 0)) {
        if (x1pos[2] == limits[4]) {
            x1pos[1] = limits[2];
        } else {
            x1pos[1] = limits[3];
        }
    } else if ((m10 <= 0) && (m6 > 0)) {
        if (x1pos[2] == limits[4]) {
            x1pos[1] = limits[2];
        } else {
            x1pos[1] = limits[3];
        }
    } else if ((m10 <= 0) && (m6 <= 0)) {
        if (x1pos[2] == limits[4]) {
            x1pos[1] = limits[3];
        } else {
            x1pos[1] = limits[2];
        }
    }
    x2pos[1] = flipYValue(x1pos[1]);
    x2pos[2] = x1pos[2];
    if ((m10 > 0) && (m2 > 0)) {
        if (y1pos[2] == limits[4]) {
            y1pos[0] = limits[1];
        } else {
            y1pos[0] = limits[0];
        }
    } else if ((m10 <= 0) && (m2 > 0)) {
        if (y1pos[2] == limits[4]) {
            y1pos[0] = limits[0];
        } else {
            y1pos[0] = limits[1];
        }
    } else if ((m10 > 0) && (m2 <= 0)) {
        if (y1pos[2] == limits[4]) {
            y1pos[0] = limits[0];
        } else {
            y1pos[0] = limits[1];
        }
    } else if ((m10 <= 0) && (m2 <= 0)) {
        if (y1pos[2] == limits[4]) {
            y1pos[0] = limits[1];
        } else {
            y1pos[0] = limits[0];
        }
    }
    y2pos[0] = flipXValue(y1pos[0]);
    y2pos[2] = y1pos[2];
    // a ruler at the origin runs through 0 of the other axis (or its nearest limit)
    auto originCrossing
        = [](double low, double high) { return (0. < low) ? low : ((0. > high) ? high : 0.); };
    if (xAtOrigin) {
        x1pos[1] = originCrossing(limits[2], limits[3]);
        x2pos[1] = x1pos[1];
    }
    if (yAtOrigin) {
        y1pos[0] = originCrossing(limits[0], limits[1]);
        y2pos[0] = y1pos[0];
    }
    if (m6 > 0) {
        z1pos[0] = limits[1];
    } else {
        z1pos[0] = limits[0];
    }
    if (m2 > 0) {
        z1pos[1] = limits[2];
    } else {
        z1pos[1] = limits[3];
    }
    if ((m10 >= 0) && (m6 >= 0) && (m2 >= 0)) {
        z2pos[0] = limits[1];
        z2pos[1] = limits[3];
    } else if ((m10 >= 0) && (m6 >= 0) && (m2 < 0)) {
        z2pos[0] = limits[0];
        z2pos[1] = limits[3];
    } else if ((m10 >= 0) && (m6 < 0) && (m2 >= 0)) {
        z2pos[0] = limits[1];
        z2pos[1] = limits[2];
    } else if ((m10 >= 0) && (m6 < 0) && (m2 < 0)) {
        z2pos[0] = limits[0];
        z2pos[1] = limits[2];
    } else if ((m10 < 0) && (m6 >= 0) && (m2 >= 0)) {
        z2pos[0] = limits[0];
        z2pos[1] = limits[2];
    } else if ((m10 < 0) && (m6 >= 0) && (m2 < 0)) {
        z2pos[0] = limits[1];
        z2pos[1] = limits[2];
    } else if ((m10 < 0) && (m6 < 0) && (m2 >= 0)) {
        z2pos[0] = limits[0];
        z2pos[1] = limits[3];
    } else if ((m10 < 0) && (m6 < 0) && (m2 < 0)) {
        z2pos[0] = limits[1];
        z2pos[1] = limits[3];
    }
    if ((m2 == 0) && (m6 == 0)) {
        x2pos[1] = flipYValue(x1pos[1]);
        x2pos[2] = x1pos[2];
        y2pos[0] = flipXValue(y1pos[0]);
    }
    // A perspective camera looking straight down or up sees the box in depth: the X and Y
    // rulers run along the top face, on the sides the up vector gives them, and Z rises at
    // the corner seen at the bottom left of the screen, towards the bottom right one, or at
    // the top left one, towards the bottom left, when the upright ruler is on the left.
    if (perspective && !is2D() && std::fabs(model[2]) <= tie && std::fabs(model[6]) <= tie
        && !xAtOrigin && !yAtOrigin
        && stringCheck(GO_X_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_BOTTOM_STR)
        && stringCheck(GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LEFT_STR)) {
        x1pos[2] = limits[5];
        x2pos[2] = limits[5];
        y1pos[2] = limits[5];
        y2pos[2] = limits[5];
        double xLowX, xLowY, xHighX, xHighY, yLowX, yLowY, yHighX, yHighY;
        gc.toPixels(limits[0], x1pos[1], limits[5], xLowX, xLowY);
        gc.toPixels(limits[1], x1pos[1], limits[5], xHighX, xHighY);
        gc.toPixels(y1pos[0], limits[2], limits[5], yLowX, yLowY);
        gc.toPixels(y1pos[0], limits[3], limits[5], yHighX, yHighY);
        const bool xUpright = std::fabs(xHighX - xLowX) < std::fabs(xHighY - xLowY);
        const double uprightX = xUpright ? (xLowX + xHighX) / 2. : (yLowX + yHighX) / 2.;
        const double levelX = xUpright ? (yLowX + yHighX) / 2. : (xLowX + xHighX) / 2.;
        const double low = uprightX < levelX ? 1. : -1.;
        double startCorner = 0.;
        double towardCorner = 0.;
        for (int corner = 0; corner < 4; ++corner) {
            const double cx = limits[corner & 1];
            const double cy = limits[2 + (corner >> 1)];
            double px = 0.;
            double py = 0.;
            gc.toPixels(cx, cy, limits[5], px, py);
            if (corner == 0 || px - low * py < startCorner) {
                startCorner = px - low * py;
                z1pos[0] = cx;
                z1pos[1] = cy;
            }
            // the ticks point away from that corner
            const double toward = low > 0. ? -(px + py) : px - py;
            if (corner == 0 || toward > towardCorner) {
                towardCorner = toward;
                z2pos[0] = cx;
                z2pos[1] = cy;
            }
        }
    }
    if ((model[6] == 0) && (model[10] == 0)) {
        y2pos[0] = y1pos[0];
        y2pos[2] = flipZValue(y1pos[2]);
        z2pos[0] = z1pos[0];
        z2pos[1] = flipYValue(z1pos[1]);
    }
    if ((model[2] == 0) && (model[10] == 0)) {
        x2pos[1] = x1pos[1];
        x2pos[2] = flipZValue(x1pos[2]);
        z2pos[0] = flipXValue(z1pos[0]);
        z2pos[1] = z1pos[1];
    }
}
//=============================================================================
double
GOAxis::flipZ(double t)
{
    std::vector<double> limits(getAxisLimits());
    if (t == limits[4]) {
        return limits[5];
    }
    return limits[4];
}
//=============================================================================
double
GOAxis::flipY(double t)
{
    std::vector<double> limits(getAxisLimits());
    if (t == limits[2]) {
        return limits[3];
    }
    return limits[2];
}
//=============================================================================
double
GOAxis::flipX(double t)
{
    std::vector<double> limits(getAxisLimits());
    if (t == limits[0]) {
        return limits[1];
    }
    return limits[0];
}
//=============================================================================
void
GOAxis::updateAxisFont()
{
    GOStringProperty* fontname
        = static_cast<GOStringProperty*>(findProperty(GO_FONT_NAME_PROPERTY_NAME_STR));
    GOFontAngleProperty* fontangle
        = static_cast<GOFontAngleProperty*>(findProperty(GO_FONT_ANGLE_PROPERTY_NAME_STR));
    GOFontWeightProperty* fontweight
        = static_cast<GOFontWeightProperty*>(findProperty(GO_FONT_WEIGHT_PROPERTY_NAME_STR));
    GOScalarProperty* fontsize
        = static_cast<GOScalarProperty*>(findProperty(GO_FONT_SIZE_PROPERTY_NAME_STR));
    GOFontUnitsProperty* fontUnits
        = static_cast<GOFontUnitsProperty*>(findProperty(GO_FONT_UNITS_PROPERTY_NAME_STR));
    const bool sizeInPixels = fontUnits->isEqual(GO_PROPERTY_VALUE_PIXELS_STR);
    m_font = makeGOFontSpec(resolveRootFontName(fontname->data()), sizeInPixels,
        sizeInPixels ? fontsize->data() : fontSizeInPoints(this), fontangle->data(),
        fontweight->data());
    setScalarDoubleDefault(GO_TEXT_HEIGHT_PROPERTY_NAME_STR,
        std::lround(FontMetrics::lineHeightPixels(
            m_font.family, fontSpecPixelSize(m_font), m_font.bold, m_font.italic)));
}
//=============================================================================
} // namespace Nelson
//=============================================================================
