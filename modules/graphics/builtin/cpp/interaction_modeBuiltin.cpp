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
#include "interaction_modeBuiltin.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static bool
isOneOf(const std::wstring& value, const wstringVector& allowed);
static std::wstring
textArgument(const ArrayOf& value, int position);
static void
switchMode(GOFigureInteractionMode& state, const std::wstring& mode, const std::wstring& option);
static void
setOption(GOFigureInteractionMode& state, const std::wstring& name, const std::wstring& value);
static std::vector<int64>
axesHandles(const ArrayOf& value);
static ArrayOf
axesOptionsStruct(const GOFigureInteractionMode& state, const std::vector<int64>& axes);
static void
setAxesOption(GOFigureInteractionMode& state, const std::vector<int64>& axes,
    const std::wstring& name, const ArrayOf& value);
//=============================================================================
// s = nelson.graphics.internal.interactionMode(fig): the exploration mode of a figure and the
// options of its
//     mode objects (Mode, ZoomDirection, ZoomMotion, PanMotion, RotateStyle, Revision).
// nelson.graphics.internal.interactionMode(fig, mode, 'on' | 'off' | 'toggle'): turns one mode on
// or off, mode
//     being 'zoom', 'pan', 'rotate', 'datacursor', 'brush' or 'plotedit'; turning one on ends
//     the other.
// nelson.graphics.internal.interactionMode(fig, option, value): sets ZoomDirection, ZoomMotion,
// PanMotion,
//     RotateStyle, or ZoomHooks, PanHooks and RotateHooks ('on' when the mode object has a
//     ButtonDownFilter, ActionPreCallback or ActionPostCallback), or DataTipSnap ('on' or
//     'off') and DataTipStyle ('datatip' or 'window') of the data cursor mode.
// s = nelson.graphics.internal.interactionMode(fig, 'AxesOptions', axes): what the modes may do in
// each axes,
//     as columns (ZoomAllowed, PanAllowed, RotateAllowed, ZoomMotion, PanMotion; a motion
//     never set is empty: the axes follows the Motion of the mode).
// nelson.graphics.internal.interactionMode(fig, 'AxesOptions', axes, name, value): sets one of them
// for every
//     axes given.
ArrayOfVector
interaction_modeBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    if (argIn.size() != 1 && argIn.size() != 3 && argIn.size() != 5) {
        Error(L"Nelson:graphics:wrongNumberOfInputs", L"Wrong number of input arguments.");
    }
    const bool axesQuery = argIn.size() == 3 && argIn[1].isRowVectorCharacterArray()
        && argIn[1].asWideString() == L"AxesOptions";
    nargoutcheck(nLhs, 0, argIn.size() == 1 || axesQuery ? 1 : 0);
    GOFigure* figure = nullptr;
    if (argIn[0].isGraphicsObject() && argIn[0].isScalar()) {
        figure = findGOFigure(argIn[0].asGraphicsObjectScalar());
    }
    if (figure == nullptr) {
        Error(L"Nelson:graphics:expectedFigure", L"Figure object expected.");
    }
    GOFigureInteractionMode& state = figure->interactionMode();
    ArrayOfVector retval;
    if (axesQuery || argIn.size() == 5) {
        if (argIn.size() == 5 && textArgument(argIn[1], 2) != L"AxesOptions") {
            Error(L"Nelson:graphics:invalidInteractionModeValue",
                L"Invalid interaction mode option or value.");
        }
        std::vector<int64> axes = axesHandles(argIn[2]);
        if (axesQuery) {
            retval << axesOptionsStruct(state, axes);
        } else {
            setAxesOption(state, axes, textArgument(argIn[3], 4), argIn[4]);
            figure->repaint();
        }
        return retval;
    }
    if (argIn.size() == 1) {
        wstringVector names = { L"Mode", L"ZoomDirection", L"ZoomMotion", L"PanMotion",
            L"RotateStyle", L"Revision" };
        ArrayOfVector values;
        values << ArrayOf::characterArray(state.mode);
        values << ArrayOf::characterArray(state.zoomDirection);
        values << ArrayOf::characterArray(state.zoomMotion);
        values << ArrayOf::characterArray(state.panMotion);
        values << ArrayOf::characterArray(state.rotateStyle);
        values << ArrayOf::doubleScalar(static_cast<double>(state.revision));
        retval << ArrayOf::structScalar(names, values);
        return retval;
    }
    std::wstring name = textArgument(argIn[1], 2);
    std::wstring value = textArgument(argIn[2], 3);
    std::wstring before = state.mode;
    if (isOneOf(name, { L"zoom", L"pan", L"rotate", L"datacursor", L"brush", L"plotedit" })) {
        switchMode(state, name, value);
    } else {
        setOption(state, name, value);
    }
    if (state.mode != before) {
        state.revision++;
    }
    // the page reads the mode, its motion and its hooks with the frame
    figure->repaint();
    return retval;
}
//=============================================================================
bool
isOneOf(const std::wstring& value, const wstringVector& allowed)
{
    return std::find(allowed.begin(), allowed.end(), value) != allowed.end();
}
//=============================================================================
std::wstring
textArgument(const ArrayOf& value, int position)
{
    if (!value.isRowVectorCharacterArray() && !value.isScalarStringArray()) {
        Error(L"Nelson:graphics:invalidArgumentType", L"Wrong type for #%d argument.", position);
    }
    return value.asWideString();
}
//=============================================================================
void
switchMode(GOFigureInteractionMode& state, const std::wstring& mode, const std::wstring& option)
{
    if (option == L"on") {
        state.mode = mode;
    } else if (option == L"off") {
        if (state.mode == mode) {
            state.mode = L"none";
        }
    } else if (option == L"toggle") {
        state.mode = state.mode == mode ? L"none" : mode;
    } else {
        Error(L"Nelson:graphics:invalidInteractionModeState",
            L"Mode state must be 'on', 'off' or 'toggle'.");
    }
}
//=============================================================================
void
setOption(GOFigureInteractionMode& state, const std::wstring& name, const std::wstring& value)
{
    const wstringVector motions = { L"horizontal", L"vertical", L"both" };
    if (name == L"ZoomDirection" && isOneOf(value, { L"in", L"out" })) {
        state.zoomDirection = value;
    } else if (name == L"ZoomMotion" && isOneOf(value, motions)) {
        state.zoomMotion = value;
    } else if (name == L"PanMotion" && isOneOf(value, motions)) {
        state.panMotion = value;
    } else if (name == L"RotateStyle" && isOneOf(value, { L"orbit", L"box" })) {
        state.rotateStyle = value;
    } else if (name == L"DataTipSnap" && isOneOf(value, { L"on", L"off" })) {
        state.dataTipSnap = value == L"on";
    } else if (name == L"DataTipStyle" && isOneOf(value, { L"datatip", L"window" })) {
        state.dataTipWindow = value == L"window";
    } else if (isOneOf(name, { L"ZoomHooks", L"PanHooks", L"RotateHooks" })
        && isOneOf(value, { L"on", L"off" })) {
        bool& hooks = name == L"ZoomHooks" ? state.zoomHooks
            : name == L"PanHooks"          ? state.panHooks
                                           : state.rotateHooks;
        hooks = value == L"on";
    } else {
        Error(L"Nelson:graphics:invalidInteractionModeValue",
            L"Invalid interaction mode option or value.");
    }
}
//=============================================================================
std::vector<int64>
axesHandles(const ArrayOf& value)
{
    if (!value.isGraphicsObject()) {
        Error(L"Nelson:graphics:invalidArgumentType", L"Wrong type for #%d argument.", 3);
    }
    std::vector<int64> handles;
    const auto* data = static_cast<const nelson_handle*>(value.dataPointer());
    for (indexType k = 0; k < value.elementCount(); k++) {
        handles.push_back(static_cast<int64>(data[k]));
    }
    return handles;
}
//=============================================================================
ArrayOf
axesOptionsStruct(const GOFigureInteractionMode& state, const std::vector<int64>& axes)
{
    const auto count = static_cast<indexType>(axes.size());
    logical* zoom = static_cast<logical*>(
        ArrayOf::allocateArrayOf(NLS_LOGICAL, count, stringVector(), false));
    logical* pan = static_cast<logical*>(
        ArrayOf::allocateArrayOf(NLS_LOGICAL, count, stringVector(), false));
    logical* rotate = static_cast<logical*>(
        ArrayOf::allocateArrayOf(NLS_LOGICAL, count, stringVector(), false));
    ArrayOf* zoomMotions = static_cast<ArrayOf*>(
        ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, count, stringVector(), false));
    ArrayOf* panMotions = static_cast<ArrayOf*>(
        ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, count, stringVector(), false));
    for (indexType k = 0; k < count; k++) {
        const GOAxesModeOptions options = state.optionsOf(axes[k]);
        zoom[k] = static_cast<logical>(options.zoomAllowed);
        pan[k] = static_cast<logical>(options.panAllowed);
        rotate[k] = static_cast<logical>(options.rotateAllowed);
        zoomMotions[k] = ArrayOf::characterArray(options.zoomMotion);
        panMotions[k] = ArrayOf::characterArray(options.panMotion);
    }
    Dimensions column(count, 1);
    wstringVector names
        = { L"ZoomAllowed", L"PanAllowed", L"RotateAllowed", L"ZoomMotion", L"PanMotion" };
    ArrayOfVector values;
    values << ArrayOf(NLS_LOGICAL, column, zoom);
    values << ArrayOf(NLS_LOGICAL, column, pan);
    values << ArrayOf(NLS_LOGICAL, column, rotate);
    values << ArrayOf(NLS_CELL_ARRAY, column, zoomMotions);
    values << ArrayOf(NLS_CELL_ARRAY, column, panMotions);
    return ArrayOf::structScalar(names, values);
}
//=============================================================================
void
setAxesOption(GOFigureInteractionMode& state, const std::vector<int64>& axes,
    const std::wstring& name, const ArrayOf& value)
{
    const bool allowName = isOneOf(name, { L"ZoomAllowed", L"PanAllowed", L"RotateAllowed" });
    const bool motionName = isOneOf(name, { L"ZoomMotion", L"PanMotion" });
    if (!allowName && !motionName) {
        Error(L"Nelson:graphics:invalidInteractionModeValue",
            L"Invalid interaction mode option or value.");
    }
    bool allowed = true;
    std::wstring motion;
    if (allowName) {
        if (!value.isLogical() || !value.isScalar()) {
            Error(L"Nelson:graphics:invalidArgumentType", L"Wrong type for #%d argument.", 5);
        }
        allowed = value.asLogicalScalar() != 0;
    } else {
        motion = textArgument(value, 5);
        if (!isOneOf(motion, { L"horizontal", L"vertical", L"both" })) {
            Error(L"Nelson:graphics:invalidInteractionModeValue",
                L"Invalid interaction mode option or value.");
        }
    }
    // the axes deleted since are forgotten
    for (auto it = state.axesOptions.begin(); it != state.axesOptions.end();) {
        it = findGraphicsObject(it->first, false) == nullptr ? state.axesOptions.erase(it)
                                                             : std::next(it);
    }
    for (int64 handle : axes) {
        GOAxesModeOptions& options = state.axesOptions[handle];
        if (name == L"ZoomAllowed") {
            options.zoomAllowed = allowed;
        } else if (name == L"PanAllowed") {
            options.panAllowed = allowed;
        } else if (name == L"RotateAllowed") {
            options.rotateAllowed = allowed;
        } else if (name == L"ZoomMotion") {
            options.zoomMotion = motion;
        } else {
            options.panMotion = motion;
        }
    }
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
