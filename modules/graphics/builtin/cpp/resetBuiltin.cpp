//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include <memory>
#include <algorithm>
#include <iterator>
#include "resetBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "NelsonException.hpp"
#include "GOAnimatedLine.hpp"
#include "GOAxis.hpp"
#include "GOColorProperty.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORoot.hpp"
#include "GOHeldDefaultProperties.hpp"
#include "GraphicsObjectFactory.hpp"
#include "InputOutputArgumentsCheckers.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static bool
isPolarAxis(GraphicsObject* object)
{
    GOGenericProperty* polarProperty = object->findProperty(GO_POLAR_AXES_PROPERTY_NAME_STR, false);
    return polarProperty && polarProperty->get().asWideString() == GO_PROPERTY_VALUE_ON_STR;
}
//=============================================================================
// An axes keeps its place when it is reset: its units, its boxes, and its cell in a grid.
static bool
isAxesPlacementProperty(const std::wstring& name)
{
    static const std::wstring names[] = { GO_UNITS_PROPERTY_NAME_STR, GO_POSITION_PROPERTY_NAME_STR,
        GO_INNER_POSITION_PROPERTY_NAME_STR, GO_OUTER_POSITION_PROPERTY_NAME_STR,
        GO_POSITION_MODE_PROPERTY_NAME_STR, GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR,
        GO_LAYOUT_PROPERTY_NAME_STR, GO_SUBPLOT_GRID_INTERNAL_PROPERTY_NAME_STR,
        GO_SUBPLOT_CELL_INTERNAL_PROPERTY_NAME_STR };
    return std::find(std::begin(names), std::end(names), name) != std::end(names);
}
//=============================================================================
static void
resetFigure(GOFigure* fig)
{
    fig->setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, GOFigure::LIGHT_BACKGROUND_GRAY,
        GOFigure::LIGHT_BACKGROUND_GRAY, GOFigure::LIGHT_BACKGROUND_GRAY);
    fig->setStringDefault(GO_NAME_PROPERTY_NAME_STR, {});
    fig->setRestrictedStringDefault(GO_NEXT_PLOT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_REPLACE_STR);
    fig->setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    fig->setRestrictedStringDefault(
        GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    fig->setRestrictedStringDefault(GO_NUMBER_TITLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    fig->setRestrictedStringDefault(
        GO_GRAPHICS_SMOOTHING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    fig->setRestrictedStringDefault(GO_INTERRUPTIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    fig->setRestrictedStringDefault(GO_BUSY_ACTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_QUEUE_STR);
    fig->setRestrictedStringDefault(
        GO_WINDOW_STATE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    fig->setRestrictedStringDefault(GO_RESIZE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
}
//=============================================================================
static void
resetObject(GraphicsObject* object)
{
    if (object->isType(GO_PROPERTY_VALUE_ROOT_STR)) {
        static_cast<GORoot*>(object)->resetProperties();
        return;
    }
    if (object->isType(GO_PROPERTY_VALUE_FIGURE_STR)) {
        resetFigure(static_cast<GOFigure*>(object));
        object->updateState();
        return;
    }

    const bool isAxes = object->isType(GO_PROPERTY_VALUE_AXES_STR);
    bool keepPolarAxis = isAxes && isPolarAxis(object);
    // a polar axes reports the 'axes' type: its defaults come from its own class
    std::unique_ptr<GraphicsObject> defaults(keepPolarAxis
            ? newGraphicsObjectForSource(object)
            : newGraphicsObjectForType(object->getType(), nullptr, true));
    if (!defaults) {
        Error(L"Nelson:graphics:unsupportedType", L"Unsupported graphics object type.");
    }
    for (const auto& name : defaults->fieldnames()) {
        if (!canCopyGraphicsProperty(defaults.get(), object, name)
            || (isAxes && isAxesPlacementProperty(name))) {
            continue;
        }
        try {
            object->findProperty(name)->set(defaults->findProperty(name)->get());
        } catch (const NelsonException&) {
        }
    }
    // A value restored under a default 'auto' mode is not a user edit, so its mode stays auto.
    for (const auto& name : defaults->fieldnames()) {
        // XLimMode goes with XLim, and the hidden XExponentMode_Hidden with XExponent_Hidden
        std::wstring valueName;
        for (const std::wstring& suffix : { std::wstring(L"Mode"), std::wstring(L"Mode_Hidden") }) {
            if (name.size() > suffix.size()
                && name.compare(name.size() - suffix.size(), suffix.size(), suffix) == 0) {
                valueName = name.substr(0, name.size() - suffix.size())
                    + (suffix.size() > 4 ? L"_Hidden" : L"");
            }
        }
        if (valueName.empty() || !object->findProperty(valueName, false)) {
            continue;
        }
        ArrayOf mode = defaults->findProperty(name)->get();
        if ((mode.isRowVectorCharacterArray() || mode.isScalarStringArray())
            && mode.asWideString() == GO_PROPERTY_VALUE_AUTO_STR) {
            object->clearChanged(valueName);
        }
    }
    // the defaults held by the figure and the containers of the object come back too
    applyHeldDefaultProperties(object, graphicsObjectParent(object),
        [isAxes](const std::wstring& name) { return isAxes && isAxesPlacementProperty(name); });
    if (object->isType(GO_PROPERTY_VALUE_AXES_STR)) {
        if (keepPolarAxis) {
            object->findProperty(GO_POLAR_AXES_PROPERTY_NAME_STR)
                ->set(ArrayOf::stringArray(GO_PROPERTY_VALUE_ON_STR));
        }
        int64 handle = findGraphicsObjectHandle(object);
        if (handle >= HANDLE_OFFSET_OBJECT) {
            static_cast<GOAxis*>(object)->restoreToolbar(handle);
        }
        // Non-writable yyaxis state is not copied by the loop above, so drop the
        // second y-ruler explicitly.
        static_cast<GOAxis*>(object)->disableDualYAxis();
        // Title, labels and secondary labels go: the axes makes new, empty ones at its
        // update. The colors of the rulers are those of the theme of the figure, as for a
        // new axes.
        for (const std::wstring& name :
            { std::wstring(GO_TITLE_PROPERTY_NAME_STR), std::wstring(GO_SUBTITLE_PROPERTY_NAME_STR),
                std::wstring(GO_X_LABEL_PROPERTY_NAME_STR),
                std::wstring(GO_Y_LABEL_PROPERTY_NAME_STR),
                std::wstring(GO_Z_LABEL_PROPERTY_NAME_STR),
                std::wstring(GO_X_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR),
                std::wstring(GO_Y_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR),
                std::wstring(GO_Z_SECONDARY_LABEL_INTERNAL_PROPERTY_NAME_STR) }) {
            GOGenericProperty* textProperty = object->findProperty(name, false);
            if (!textProperty) {
                continue;
            }
            ArrayOf value = textProperty->get();
            if (value.isGraphicsObject() && value.isScalar()) {
                const nelson_handle* text = static_cast<const nelson_handle*>(value.dataPointer());
                deleteGraphicsObject(static_cast<int64>(text[0]), false, true);
            }
        }
        if (GOFigure* fig = static_cast<GOAxis*>(object)->getParentFigure()) {
            // the restored background has no mode: it is not a user edit
            object->clearChanged(GO_COLOR_PROPERTY_NAME_STR);
            fig->applyThemeToObject(object);
            // as a new axes, it takes the colormap and the alphamap of its figure
            for (const std::wstring& name : { std::wstring(GO_COLOR_MAP_PROPERTY_NAME_STR),
                     std::wstring(GO_ALPHA_MAP_PROPERTY_NAME_STR) }) {
                GOGenericProperty* fromFigure = fig->findProperty(name, false);
                GOGenericProperty* onAxes = object->findProperty(name, false);
                if (fromFigure && onAxes) {
                    onAxes->set(fromFigure->get());
                }
            }
        }
    } else if (object->isType(GO_PROPERTY_VALUE_ANIMATED_LINE_STR)) {
        static_cast<GOAnimatedLine*>(object)->clearPoints();
    }
    // a cartesian axes is brought up to date at its next read or paint, as after a set
    GOAxis* axis = dynamic_cast<GOAxis*>(object);
    if (axis != nullptr && !axis->isPolarAxes() && !axis->usesUiAxesLayout()) {
        axis->markStateDirty();
    } else {
        object->updateState();
    }
}
//=============================================================================
ArrayOfVector
resetBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 1);
    nargoutcheck(nLhs, 0, 0);
    if (!argIn[0].isGraphicsObject()) {
        Error(L"Nelson:graphics:expectedGraphicsObject:expectedGraphicsObjectS",
            L"Expected graphics object(s).");
    }
    const nelson_handle* handles = static_cast<const nelson_handle*>(argIn[0].dataPointer());
    for (indexType k = 0; k < argIn[0].elementCount(); ++k) {
        resetObject(graphicsObjectFromHandle(handles[k], true));
    }
    return {};
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
