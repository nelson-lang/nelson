//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <algorithm>
#include <cmath>
#include <vector>
#include <utility>
#include "GOCallbackProperty.hpp"
#include "GOFigure.hpp"
#include "GOFigureHost.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOUIWebChildren.hpp"
#include "GOVectorFourDoubleProperty.hpp"
#include "SizeChangedDispatcher.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
static double
unitsPerInch(const std::wstring& units);
static std::vector<double>
paperTypeInches(const std::wstring& type, bool landscape);
static std::wstring
paperTypeOfSize(const std::vector<double>& inches, const std::wstring& current, bool landscape);
static std::vector<double>
paperToInches(const std::vector<double>& position, const std::wstring& units,
    const std::vector<double>& paperInches);
static std::vector<double>
paperFromInches(const std::vector<double>& position, const std::wstring& units,
    const std::vector<double>& paperInches);
//=============================================================================
void
GOFigure::refreshPaperPosition()
{
    // auto: the figure, at 96 pixels per inch, centered on the page
    if (!stringCheck(GO_PAPER_POSITION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR)
        || m_paperSizeInches.size() != 2) {
        return;
    }
    std::vector<double> position = findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    const double figureInches = unitsPerInch(findStringProperty(GO_UNITS_PROPERTY_NAME_STR));
    if (position.size() < 4 || figureInches <= 0) {
        return;
    }
    const double width = position[2] / figureInches;
    const double height = position[3] / figureInches;
    std::vector<double> inches = { (m_paperSizeInches[0] - width) / 2.0,
        (m_paperSizeInches[1] - height) / 2.0, width, height };
    std::vector<double> paper = paperFromInches(
        inches, findStringProperty(GO_PAPER_UNITS_PROPERTY_NAME_STR), m_paperSizeInches);
    static_cast<GOFourVectorProperty*>(findProperty(GO_PAPER_POSITION_PROPERTY_NAME_STR))
        ->value(paper[0], paper[1], paper[2], paper[3]);
}
//=============================================================================
void
GOFigure::refreshPaperProperties()
{
    // a PaperPosition given by hand stays where it is put
    if (hasChanged(GO_PAPER_POSITION_PROPERTY_NAME_STR)) {
        if (isAuto(GO_PAPER_POSITION_MODE_PROPERTY_NAME_STR)) {
            toManual(GO_PAPER_POSITION_MODE_PROPERTY_NAME_STR);
        }
        clearChanged(GO_PAPER_POSITION_PROPERTY_NAME_STR);
    }
    const bool unitsChanged = hasChanged(GO_PAPER_UNITS_PROPERTY_NAME_STR);
    const bool typeChanged = hasChanged(GO_PAPER_TYPE_PROPERTY_NAME_STR);
    const bool sizeChanged = hasChanged(GO_PAPER_SIZE_PROPERTY_NAME_STR);
    const bool orientationChanged = hasChanged(GO_PAPER_ORIENTATION_PROPERTY_NAME_STR);
    const bool modeChanged = hasChanged(GO_PAPER_POSITION_MODE_PROPERTY_NAME_STR);
    const std::wstring units = findStringProperty(GO_PAPER_UNITS_PROPERTY_NAME_STR);
    const std::wstring orientation = findStringProperty(GO_PAPER_ORIENTATION_PROPERTY_NAME_STR);
    const bool firstTime = m_paperSizeInches.size() != 2;
    if (!firstTime && !unitsChanged && !typeChanged && !sizeChanged && !orientationChanged
        && !modeChanged) {
        return;
    }
    if (firstTime) {
        m_paperUnits = units;
        m_paperOrientation = orientation;
        m_paperSizeInches = paperTypeInches(findStringProperty(GO_PAPER_TYPE_PROPERTY_NAME_STR),
            orientation != GO_PROPERTY_VALUE_PORTRAIT_STR);
    }
    auto* paperPosition
        = static_cast<GOFourVectorProperty*>(findProperty(GO_PAPER_POSITION_PROPERTY_NAME_STR));
    // a manual PaperPosition keeps its place on the page in the new units
    if (unitsChanged && units != m_paperUnits) {
        std::vector<double> position
            = findVectorDoubleProperty(GO_PAPER_POSITION_PROPERTY_NAME_STR);
        if (position.size() == 4) {
            std::vector<double> paper = paperFromInches(
                paperToInches(position, m_paperUnits, m_paperSizeInches), units, m_paperSizeInches);
            paperPosition->value(paper[0], paper[1], paper[2], paper[3]);
        }
    }
    const std::wstring type = findStringProperty(GO_PAPER_TYPE_PROPERTY_NAME_STR);
    const bool turned = (orientation == GO_PROPERTY_VALUE_PORTRAIT_STR)
        != (m_paperOrientation == GO_PROPERTY_VALUE_PORTRAIT_STR);
    if (typeChanged && type != L"<custom>") {
        m_paperSizeInches = paperTypeInches(type, orientation != GO_PROPERTY_VALUE_PORTRAIT_STR);
    } else if (sizeChanged && units != GO_PROPERTY_VALUE_NORMALIZED_STR) {
        std::vector<double> size = findVectorDoubleProperty(GO_PAPER_SIZE_PROPERTY_NAME_STR);
        const double perInch = unitsPerInch(units);
        if (size.size() == 2 && perInch > 0) {
            m_paperSizeInches = { size[0] / perInch, size[1] / perInch };
        }
        setRestrictedStringDefault(GO_PAPER_TYPE_PROPERTY_NAME_STR,
            paperTypeOfSize(
                m_paperSizeInches, type, orientation != GO_PROPERTY_VALUE_PORTRAIT_STR));
    } else if (orientationChanged && turned) {
        // a turn of the page swaps its sides, whatever they are
        std::swap(m_paperSizeInches[0], m_paperSizeInches[1]);
    }
    std::vector<double> size = { 1.0, 1.0 };
    if (units != GO_PROPERTY_VALUE_NORMALIZED_STR) {
        const double perInch = unitsPerInch(units);
        size = { m_paperSizeInches[0] * perInch, m_paperSizeInches[1] * perInch };
    }
    setTwoVectorDefault(GO_PAPER_SIZE_PROPERTY_NAME_STR, size[0], size[1]);
    m_paperUnits = units;
    m_paperOrientation = orientation;
    clearChanged({ GO_PAPER_UNITS_PROPERTY_NAME_STR, GO_PAPER_TYPE_PROPERTY_NAME_STR,
        GO_PAPER_SIZE_PROPERTY_NAME_STR, GO_PAPER_ORIENTATION_PROPERTY_NAME_STR,
        GO_PAPER_POSITION_MODE_PROPERTY_NAME_STR });
    refreshPaperPosition();
}
//=============================================================================
void
GOFigure::refreshDrawLaterProperty(bool forceUpdate)
{
    if (hasChanged(GO_DRAW_LATER_PROPERTY_NAME_STR) || forceUpdate) {
        GOOnOffProperty* drawLaterProperty
            = static_cast<GOOnOffProperty*>(findProperty(GO_DRAW_LATER_PROPERTY_NAME_STR));
        if (!drawLaterProperty->asBool()) {
            if (m_win && !m_win->isHeadlessHost()) {
                m_win->requestHostRepaintNow();
            } else {
                repaint();
            }
        }
        clearChanged(GO_DRAW_LATER_PROPERTY_NAME_STR);
    }
};
//=============================================================================
void
GOFigure::setOuterPosition(int x, int y, int w, int h)
{
}
//=============================================================================
void
GOFigure::getOuterPosition(int& x, int& y, int& w, int& h)
{
}
//=============================================================================
void
GOFigure::setInnerPosition(int x, int y, int w, int h)
{
}
//=============================================================================
void
GOFigure::getInnerPosition(int& x, int& y, int& w, int& h)
{
}
//=============================================================================
void
GOFigure::setPosition(int x, int y, int w, int h)
{
}
//=============================================================================
void
GOFigure::getPosition(int& x, int& y, int& w, int& h)
{
}
//=============================================================================
bool
GOFigure::applyWebWindowGeometry(int x, int y, int width, int height)
{
    std::vector<double> previous = findVectorDoubleProperty(GO_POSITION_PROPERTY_NAME_STR);
    const bool sizeChanged = previous.size() < 4 || previous[2] != width || previous[3] != height;
    setFourVectorDefault(GO_POSITION_PROPERTY_NAME_STR, x, y, width, height);
    setFourVectorDefault(GO_INNER_POSITION_PROPERTY_NAME_STR, x, y, width, height);
    setFourVectorDefault(GO_OUTER_POSITION_PROPERTY_NAME_STR, x, y, width, height);
    setRenderingSize(width, height, 1.0);
    refreshPaperPosition();
    if (sizeChanged) {
        // setRenderingSize flagged the children layout stale: re-derive the auto
        // axes Positions for the new drawing area before the repaint.
        refreshChildrenLayout();
        // Containers first, the figure last.
        uiNotifyWebContainerSizes(this);
    }
    notifyFigureSizeReported(this, sizeChanged);
    if (sizeChanged) {
        repaint();
    }
    return true;
}
//=============================================================================
//=============================================================================
// 0 for units that are not a length (normalized, characters)
static double
unitsPerInch(const std::wstring& units)
{
    if (units == GO_PROPERTY_VALUE_INCHES_STR) {
        return 1.0;
    }
    if (units == GO_PROPERTY_VALUE_CENTIMETERS_STR) {
        return 2.54;
    }
    if (units == GO_PROPERTY_VALUE_POINTS_STR) {
        return 72.0;
    }
    if (units == GO_PROPERTY_VALUE_PIXELS_STR) {
        return 96.0;
    }
    return 0.0;
}
//=============================================================================
static const std::vector<std::pair<std::wstring, std::pair<double, double>>>&
paperTypeSizes()
{
    // portrait sizes in inches; the first of two types of the same size is the one named
    static const std::vector<std::pair<std::wstring, std::pair<double, double>>> sizes
        = { { L"usletter", { 8.5, 11 } }, { L"uslegal", { 8.5, 14 } },
              { L"A0", { 33.1354, 46.8466 } }, { L"A1", { 23.4036, 33.1354 } },
              { L"A2", { 16.548, 23.4036 } }, { L"A3", { 11.6944, 16.5278 } },
              { L"A4", { 8.267716, 11.692913 } }, { L"A5", { 5.8472, 8.2639 } },
              { L"B0", { 40.5426, 57.3664 } }, { L"B1", { 28.6832, 40.5032 } },
              { L"B2", { 20.2516, 28.6832 } }, { L"B3", { 14.3416, 20.2516 } },
              { L"B4", { 10.1258, 14.3416 } }, { L"B5", { 7.1708, 10.1258 } },
              { L"A", { 8.5, 11 } }, { L"B", { 11, 17 } }, { L"C", { 17, 22 } },
              { L"D", { 22, 34 } }, { L"E", { 34, 44 } }, { L"arch-A", { 9, 12 } },
              { L"arch-B", { 12, 18 } }, { L"arch-C", { 18, 24 } }, { L"arch-D", { 24, 36 } },
              { L"arch-E", { 36, 48 } }, { L"tabloid", { 11, 17 } } };
    return sizes;
}
//=============================================================================
static std::vector<double>
paperTypeInches(const std::wstring& type, bool landscape)
{
    const auto& sizes = paperTypeSizes();
    auto byName = [&](const std::wstring& name) {
        return std::find_if(sizes.begin(), sizes.end(),
            [&](const std::pair<std::wstring, std::pair<double, double>>& entry) {
                return entry.first == name;
            });
    };
    auto it = byName(type);
    std::pair<double, double> size = it == sizes.end() ? byName(L"A4")->second : it->second;
    if (landscape) {
        return { size.second, size.first };
    }
    return { size.first, size.second };
}
//=============================================================================
// a size given by hand names the type it is, in the orientation of the page, else '<custom>'
static std::wstring
paperTypeOfSize(const std::vector<double>& inches, const std::wstring& current, bool landscape)
{
    constexpr double tolerance = 0.01;
    auto matches = [&](const std::wstring& type) {
        std::vector<double> size = paperTypeInches(type, landscape);
        return std::fabs(size[0] - inches[0]) < tolerance
            && std::fabs(size[1] - inches[1]) < tolerance;
    };
    if (inches.size() != 2) {
        return L"<custom>";
    }
    if (current != L"<custom>" && matches(current)) {
        return current;
    }
    for (const auto& entry : paperTypeSizes()) {
        if (matches(entry.first)) {
            return entry.first;
        }
    }
    return L"<custom>";
}
//=============================================================================
static std::vector<double>
paperToInches(const std::vector<double>& position, const std::wstring& units,
    const std::vector<double>& paperInches)
{
    if (units == GO_PROPERTY_VALUE_NORMALIZED_STR) {
        return { position[0] * paperInches[0], position[1] * paperInches[1],
            position[2] * paperInches[0], position[3] * paperInches[1] };
    }
    const double perInch = unitsPerInch(units);
    return { position[0] / perInch, position[1] / perInch, position[2] / perInch,
        position[3] / perInch };
}
//=============================================================================
static std::vector<double>
paperFromInches(const std::vector<double>& position, const std::wstring& units,
    const std::vector<double>& paperInches)
{
    if (units == GO_PROPERTY_VALUE_NORMALIZED_STR) {
        return { position[0] / paperInches[0], position[1] / paperInches[1],
            position[2] / paperInches[0], position[3] / paperInches[1] };
    }
    const double perInch = unitsPerInch(units);
    return { position[0] * perInch, position[1] * perInch, position[2] * perInch,
        position[3] * perInch };
}
//=============================================================================
} // namespace Nelson
//=============================================================================
