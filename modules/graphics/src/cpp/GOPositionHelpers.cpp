//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GOPositionHelpers.hpp"
#include "GraphicsObject.hpp"
#include "ArrayOf.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOSurfaceScale.hpp"
#include "UnitsConversionHelpers.hpp"
#include "GOFigure.hpp"
#include "GOAxis.hpp"
#include <algorithm>
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include <algorithm>
//=============================================================================
namespace Nelson {
//=============================================================================
static bool
isFourVector(const std::vector<double>& value)
{
    return value.size() == 4;
}
//=============================================================================
static bool
setFourIfPresent(GraphicsObject* object, const std::wstring& name, const std::vector<double>& value)
{
    if (!object || !isFourVector(value) || !object->haveProperty(name)) {
        return false;
    }
    auto* property = static_cast<GOFourVectorProperty*>(object->findProperty(name, false));
    if (!property) {
        return false;
    }
    property->value(value[0], value[1], value[2], value[3]);
    object->clearChanged(name);
    return true;
}
//=============================================================================
static bool
setStringIfPresent(GraphicsObject* object, const std::wstring& name, const std::wstring& value)
{
    if (!object || !object->haveProperty(name)) {
        return false;
    }
    GOGenericProperty* property = object->findProperty(name, false);
    if (!property) {
        return false;
    }
    property->set(ArrayOf::stringArray(value));
    object->clearChanged(name);
    return true;
}
//=============================================================================
static std::vector<double>
selectedPosition(GraphicsObject* object)
{
    if (!object) {
        return {};
    }
    if (object->hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR)) {
        return object->findVectorDoubleProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    }
    if (object->hasChanged(GO_INNER_POSITION_PROPERTY_NAME_STR)) {
        return object->findVectorDoubleProperty(GO_INNER_POSITION_PROPERTY_NAME_STR);
    }
    return object->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
}
//=============================================================================
bool
syncSimplePositionTriplet(GraphicsObject* object)
{
    if (!object) {
        return false;
    }
    bool changed = object->hasChanged(GO_POSITION_PROPERTY_NAME_STR)
        || object->hasChanged(GO_INNER_POSITION_PROPERTY_NAME_STR)
        || object->hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    if (!changed) {
        return false;
    }
    std::vector<double> position = selectedPosition(object);
    if (!isFourVector(position)) {
        return false;
    }
    setFourIfPresent(object, GO_POSITION_PROPERTY_NAME_STR, position);
    setFourIfPresent(object, GO_INNER_POSITION_PROPERTY_NAME_STR, position);
    setFourIfPresent(object, GO_OUTER_POSITION_PROPERTY_NAME_STR, position);
    return true;
}
//=============================================================================
bool
syncInnerDrivenPositionTriplet(GraphicsObject* object)
{
    if (!object) {
        return false;
    }
    bool positionChanged = object->hasChanged(GO_POSITION_PROPERTY_NAME_STR);
    bool innerChanged = object->hasChanged(GO_INNER_POSITION_PROPERTY_NAME_STR);
    if (!positionChanged && !innerChanged) {
        return false;
    }
    std::vector<double> position = innerChanged
        ? object->findVectorDoubleProperty(GO_INNER_POSITION_PROPERTY_NAME_STR)
        : object->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (!isFourVector(position)) {
        return false;
    }
    setFourIfPresent(object, GO_POSITION_PROPERTY_NAME_STR, position);
    setFourIfPresent(object, GO_INNER_POSITION_PROPERTY_NAME_STR, position);
    if (object->haveProperty(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR)) {
        setStringIfPresent(
            object, GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_INNERPOSITION_STR);
    }
    return true;
}
//=============================================================================
std::vector<double>
chartInnerFromOuter(GraphicsObject* object, const std::vector<double>& outer,
    const double margins[4], double capPixels, int& figureWidth, int& figureHeight)
{
    figureWidth = 0;
    figureHeight = 0;
    if (outer.size() != 4) {
        return {};
    }
    GOFigure* figure = object ? object->getParentFigure() : nullptr;
    bool onFigure = false;
    if (figure && object->haveProperty(GO_PARENT_PROPERTY_NAME_STR)
        && object->findStringProperty(GO_UNITS_PROPERTY_NAME_STR)
            == GO_PROPERTY_VALUE_NORMALIZED_STR) {
        auto* parent = static_cast<GOGObjectsProperty*>(
            object->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
        onFigure = parent && parent->data().size() == 1 && parent->data()[0] < HANDLE_OFFSET_OBJECT
            && findGOFigure(parent->data()[0]) == figure;
    }
    double width = 0;
    double height = 0;
    if (onFigure) {
        figureWidth = figure->getLayoutWidth();
        figureHeight = figure->getLayoutHeight();
        width = figureWidth;
        height = figureHeight;
    }
    return insetOuterBox(outer, margins, capPixels, width, height);
}
//=============================================================================
std::vector<double>
insetOuterBox(const std::vector<double>& outer, const double margins[4], double capPixels,
    double width, double height)
{
    if (outer.size() != 4) {
        return {};
    }
    double inset[4];
    for (int k = 0; k < 4; ++k) {
        double extent = (k % 2 == 0) ? outer[2] : outer[3];
        double screen = (k % 2 == 0) ? width : height;
        inset[k] = margins[k] * extent;
        if (screen > 0 && capPixels > 0) {
            inset[k] = std::min(inset[k], capPixels / screen);
        }
    }
    return { outer[0] + inset[0], outer[1] + inset[1], outer[2] - inset[0] - inset[2],
        outer[3] - inset[1] - inset[3] };
}
//=============================================================================
// Outer extent around an inner extent with margins m0 and m1 of the outer extent, each
// no larger than cap (cap <= 0: no cap).
static void
outerExtentAround(double innerStart, double innerExtent, double m0, double m1, double cap,
    double& outerStart, double& outerExtent)
{
    double first = 0;
    double second = 0;
    outerExtent = innerExtent / (1.0 - m0 - m1);
    if (cap > 0) {
        bool firstCapped = m0 * outerExtent > cap;
        bool secondCapped = m1 * outerExtent > cap;
        if (firstCapped && !secondCapped) {
            outerExtent = (innerExtent + cap) / (1.0 - m1);
            secondCapped = m1 * outerExtent > cap;
        } else if (secondCapped && !firstCapped) {
            outerExtent = (innerExtent + cap) / (1.0 - m0);
            firstCapped = m0 * outerExtent > cap;
        }
        if (firstCapped && secondCapped) {
            outerExtent = innerExtent + 2.0 * cap;
        }
        first = firstCapped ? cap : m0 * outerExtent;
    } else {
        first = m0 * outerExtent;
    }
    outerStart = innerStart - first;
}
//=============================================================================
std::vector<double>
outerBoxAroundInset(const std::vector<double>& inner, const double margins[4], double capPixels,
    double width, double height)
{
    if (inner.size() != 4) {
        return {};
    }
    std::vector<double> outer(4);
    double capX = (width > 0 && capPixels > 0) ? capPixels / width : 0;
    double capY = (height > 0 && capPixels > 0) ? capPixels / height : 0;
    outerExtentAround(inner[0], inner[2], margins[0], margins[2], capX, outer[0], outer[2]);
    outerExtentAround(inner[1], inner[3], margins[1], margins[3], capY, outer[1], outer[3]);
    return outer;
}
//=============================================================================
// Lines of a chart text property; 0 when empty.
static int
chartTextLines(GraphicsObject* chart, const std::wstring& name)
{
    if (!chart->haveProperty(name)) {
        return 0;
    }
    const std::wstring text = chart->findStringProperty(name);
    if (text.empty()) {
        return 0;
    }
    return 1 + static_cast<int>(std::count(text.begin(), text.end(), L'\n'));
}
//=============================================================================
// Pulls the bottom and top of inner in so that the decorations of the chart, written at
// fontPoints and measured by the hosted axes, fit 8 points inside outer.
static void
leaveDecorationRoom(GraphicsObject* chart, GraphicsObject* hostedAxes, double fontPoints,
    const std::vector<double>& outer, std::vector<double>& inner, int height, bool withTexts = true)
{
    GOAxis* axis = dynamic_cast<GOAxis*>(hostedAxes);
    if (!axis || outer.size() != 4 || inner.size() != 4 || height <= 0) {
        return;
    }
    const std::vector<double> room = axis->chartDecorationInsetPixels(fontPoints,
        withTexts ? chartTextLines(chart, GO_COORDINATE_LABEL_PROPERTY_NAME_STR) : 0,
        withTexts ? chartTextLines(chart, GO_TITLE_PROPERTY_NAME_STR) : 0);
    const double gap = 8. * 96. / 72.;
    const double bottom = std::max(inner[1] - outer[1], (room[0] + gap) / height);
    const double top
        = std::max(outer[1] + outer[3] - inner[1] - inner[3], (room[1] + gap) / height);
    const double extent = outer[3] - bottom - top;
    if (extent > 0.) {
        inner[1] = outer[1] + bottom;
        inner[3] = extent;
    }
}
//=============================================================================
void
layoutHostedChartPosition(GraphicsObject* chart, GraphicsObject* hostedAxes, int& layoutWidth,
    int& layoutHeight, double decorationFontPoints, bool relayoutNow, double rightRoomPixels)
{
    if (chart == nullptr || !chart->haveProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR)
        || !chart->haveProperty(GO_POSITION_PROPERTY_NAME_STR)) {
        return;
    }
    bool outerChanged = chart->hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    bool innerChanged = chart->hasChanged(GO_POSITION_PROPERTY_NAME_STR)
        || chart->hasChanged(GO_INNER_POSITION_PROPERTY_NAME_STR);
    syncOuterDrivenPositionTriplet(chart);
    bool normalized
        = chart->findStringProperty(GO_UNITS_PROPERTY_NAME_STR) == GO_PROPERTY_VALUE_NORMALIZED_STR;
    GOFigure* figure = chart->getParentFigure();
    int width = (figure && normalized) ? figure->getLayoutWidth() : 0;
    int height = (figure && normalized) ? figure->getLayoutHeight() : 0;
    bool resized = (width != layoutWidth) || (height != layoutHeight);
    layoutWidth = width;
    layoutHeight = height;
    bool outerDriven = chart->findStringProperty(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR)
        == GO_PROPERTY_VALUE_OUTERPOSITION_STR;
    static const double margins[4] = { 0.13, 0.11, 0.095, 0.075 };
    // a figure resize flags the Position of its children: an outer-driven chart is laid again
    bool relayout = normalized && (outerChanged || (outerDriven && (resized || relayoutNow)));
    if (!relayout && innerChanged && syncInnerDrivenPositionTriplet(chart)) {
        // a given Position keeps its place; the outer box is laid around it
        if (normalized) {
            std::vector<double> outer = outerBoxAroundInset(
                chart->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR), margins,
                CHART_LOOSE_MARGIN_CAP_PIXELS, width, height);
            if (outer.size() == 4) {
                chart->setFourVectorDefault(
                    GO_OUTER_POSITION_PROPERTY_NAME_STR, outer[0], outer[1], outer[2], outer[3]);
            }
        }
    } else if (relayout) {
        const std::vector<double> outer
            = chart->findVectorDoubleProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR);
        std::vector<double> inner
            = insetOuterBox(outer, margins, CHART_LOOSE_MARGIN_CAP_PIXELS, width, height);
        if (decorationFontPoints > 0.) {
            leaveDecorationRoom(chart, hostedAxes, decorationFontPoints, outer, inner, height);
        }
        if (rightRoomPixels > 0. && width > 0 && inner.size() == 4 && outer.size() == 4) {
            const double right = outer[0] + outer[2] - rightRoomPixels / width;
            if (inner[0] + inner[2] > right) {
                inner[2] = std::max(0., right - inner[0]);
            }
        }
        if (inner.size() == 4) {
            chart->setFourVectorDefault(
                GO_POSITION_PROPERTY_NAME_STR, inner[0], inner[1], inner[2], inner[3]);
            chart->setFourVectorDefault(
                GO_INNER_POSITION_PROPERTY_NAME_STR, inner[0], inner[1], inner[2], inner[3]);
        }
    }
    if (hostedAxes == nullptr || !normalized
        || hostedAxes->findStringProperty(GO_UNITS_PROPERTY_NAME_STR)
            != GO_PROPERTY_VALUE_NORMALIZED_STR) {
        return;
    }
    std::vector<double> position = chart->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    if (position.size() == 4
        && position != hostedAxes->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR)) {
        hostedAxes->findProperty(GO_POSITION_PROPERTY_NAME_STR)
            ->set(ArrayOf::doubleRowVector(position));
        hostedAxes->updateState();
    }
}
//=============================================================================
double
hostedChartRulerLength(GraphicsObject* chart, GraphicsObject* hostedAxes, double fontPoints)
{
    GOFigure* figure = chart ? chart->getParentFigure() : nullptr;
    if (figure == nullptr
        || chart->findStringProperty(GO_UNITS_PROPERTY_NAME_STR)
            != GO_PROPERTY_VALUE_NORMALIZED_STR) {
        return 0.;
    }
    const int width = figure->getLayoutWidth();
    const int height = figure->getLayoutHeight();
    if (chart->findStringProperty(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR)
        != GO_PROPERTY_VALUE_OUTERPOSITION_STR) {
        const std::vector<double> position
            = chart->findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
        return position.size() == 4 ? position[3] * height : 0.;
    }
    static const double margins[4] = { 0.13, 0.11, 0.095, 0.075 };
    const std::vector<double> outer
        = chart->findVectorDoubleProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR);
    std::vector<double> inner
        = insetOuterBox(outer, margins, CHART_LOOSE_MARGIN_CAP_PIXELS, width, height);
    if (fontPoints > 0.) {
        leaveDecorationRoom(chart, hostedAxes, fontPoints, outer, inner, height, false);
    }
    return inner.size() == 4 ? inner[3] * height : 0.;
}
//=============================================================================
bool
syncOuterDrivenPositionTriplet(GraphicsObject* object)
{
    if (!object || !object->hasChanged(GO_OUTER_POSITION_PROPERTY_NAME_STR)) {
        return false;
    }
    if (object->haveProperty(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR)) {
        setStringIfPresent(
            object, GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OUTERPOSITION_STR);
    }
    return true;
}
//=============================================================================
bool
setPositionConstraintIfPresent(GraphicsObject* object, const std::wstring& value)
{
    return setStringIfPresent(object, GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR, value);
}
//=============================================================================
void
reconcilePositionPixelOrigin(GraphicsObject* object)
{
    const std::wstring names[] = { GO_POSITION_PROPERTY_NAME_STR,
        GO_INNER_POSITION_PROPERTY_NAME_STR, GO_OUTER_POSITION_PROPERTY_NAME_STR };
    for (const std::wstring& name : names) {
        if (object == nullptr || !object->haveProperty(name) || !object->hasChanged(name)) {
            continue;
        }
        if (auto* shifted
            = dynamic_cast<GOPixelOriginPositionProperty*>(object->findProperty(name, false))) {
            shifted->reconcileUnits();
        }
    }
}
//=============================================================================
bool
syncPositionUnitsTriplet(GraphicsObject* object, const std::wstring& previousUnits,
    const std::wstring& currentUnits, double width, double height, bool pixelOrigin)
{
    if (!object) {
        return false;
    }
    bool converted = false;
    if (previousUnits == currentUnits) {
        return false;
    }
    const std::wstring names[] = { GO_POSITION_PROPERTY_NAME_STR,
        GO_INNER_POSITION_PROPERTY_NAME_STR, GO_OUTER_POSITION_PROPERTY_NAME_STR };
    for (const std::wstring& name : names) {
        if (!object->haveProperty(name)) {
            continue;
        }
        auto* shifted
            = dynamic_cast<GOPixelOriginPositionProperty*>(object->findProperty(name, false));
        // properties apply in argument order: a position given after Units is in the new units.
        if (positionSetAfterUnits(object, name)) {
            if (shifted) {
                shifted->reconcileUnits();
            }
            continue;
        }
        std::vector<double> position = object->findVectorDoubleProperty(name);
        if (!isFourVector(position)) {
            continue;
        }
        bool wasChanged = object->hasChanged(name);
        if (pixelOrigin) {
            convertPositionPixelOrigin(previousUnits, currentUnits, position, width, height);
        } else {
            convertPosition(previousUnits, currentUnits, position, width, height);
        }
        setFourIfPresent(object, name, position);
        if (shifted) {
            shifted->adoptOwnerUnits();
        }
        // keep the flag so the position triplet sync still propagates it.
        if (wasChanged) {
            object->findProperty(name, false)->setModified(true);
        }
        converted = true;
    }
    return converted;
}
//=============================================================================
bool
positionSetAfterUnits(GraphicsObject* object, const std::wstring& name)
{
    if (object == nullptr || !object->haveProperty(name) || !object->hasChanged(name)
        || !object->haveProperty(GO_UNITS_PROPERTY_NAME_STR)) {
        return false;
    }
    auto* position = dynamic_cast<GOFourVectorProperty*>(object->findProperty(name, false));
    auto* units
        = dynamic_cast<GOUnitsProperty*>(object->findProperty(GO_UNITS_PROPERTY_NAME_STR, false));
    if (position == nullptr || units == nullptr) {
        return false;
    }
    return position->getSetOrder() > units->getSetOrder();
}
//=============================================================================
void
syncChartPositionUnits(GraphicsObject* object, bool clearPositionChanged)
{
    if (object == nullptr || !object->haveProperty(GO_UNITS_PROPERTY_NAME_STR)) {
        return;
    }
    if (object->hasChanged(GO_UNITS_PROPERTY_NAME_STR)) {
        auto* unitsProperty = dynamic_cast<GOUnitsProperty*>(
            object->findProperty(GO_UNITS_PROPERTY_NAME_STR, false));
        if (unitsProperty != nullptr) {
            std::wstring previousUnits = unitsProperty->getPreviousUnits();
            std::wstring currentUnits = unitsProperty->data();
            double width = 0;
            double height = 0;
            axesParentLogicalSizeInPixels(object, width, height);
            // pixel origin 1: the stored value is the shown value in pixel units.
            syncPositionUnitsTriplet(object, previousUnits, currentUnits, width, height, true);
        }
        object->clearChanged(GO_UNITS_PROPERTY_NAME_STR);
    }
    // drop stale Position flags so a later Units change still converts.
    if (!clearPositionChanged) {
        return;
    }
    const std::wstring names[] = { GO_POSITION_PROPERTY_NAME_STR,
        GO_INNER_POSITION_PROPERTY_NAME_STR, GO_OUTER_POSITION_PROPERTY_NAME_STR };
    for (const std::wstring& name : names) {
        if (object->haveProperty(name)) {
            object->clearChanged(name);
        }
    }
}
//=============================================================================
void
fitPositionToShape(GraphicsObject* object, double ratio, bool swap)
{
    if (object == nullptr || ratio <= 0
        || !object->stringCheck(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_PIXELS_STR)) {
        return;
    }
    for (const wchar_t* name :
        { GO_POSITION_PROPERTY_NAME_STR, GO_INNER_POSITION_PROPERTY_NAME_STR }) {
        if (!swap && !object->hasChanged(name)) {
            continue;
        }
        auto* property = dynamic_cast<GOFourVectorProperty*>(object->findProperty(name, false));
        if (property == nullptr) {
            continue;
        }
        double width = swap ? property->at(3) : property->at(2);
        double height = swap ? property->at(2) : property->at(3);
        // the largest shape of that ratio inside the given size
        if (width > height * ratio) {
            width = height * ratio;
        } else {
            height = width / ratio;
        }
        if (property->at(2) != width || property->at(3) != height) {
            property->at(2) = width;
            property->at(3) = height;
            property->setModified(true);
        }
    }
}
//=============================================================================
} // namespace Nelson
//=============================================================================
