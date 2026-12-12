//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "graphics_object_getBuiltin.hpp"
#include "GOReferenceHiddenProperties.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "GraphicsObject.hpp"
#include "GOAxis.hpp"
#include "GOFigure.hpp"
#include "GOImplicitFunctionLine.hpp"
#include "GOText.hpp"
#include "GODataTip.hpp"
#include "DataTipModel.hpp"
#include "GOAxesLayoutManager.hpp"
#include "GOHelpers.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORoot.hpp"
#include "GORuler.hpp"
#include "GOHeldDefaultProperties.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GORulerTypedValues.hpp"
#include "FindObj.hpp"
#include "StringHelpers.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "ClassdefParser.hpp"
#include "FunctionDef.hpp"
#include "Context.hpp"
#include "GOReferenceSurfaceMask.hpp"
#include <algorithm>
#include <cmath>
#include <utility>
#include <vector>
//=============================================================================
using namespace Nelson;
//=============================================================================
static void
settleAxesStateFor(GraphicsObject* fp);
//=============================================================================
static bool
isAxesTextHandleProperty(const std::wstring& name);
//=============================================================================
// A pure on/off property reports a nelson.lang.OnOffSwitchState enumeration instead of a
// plain 'on'/'off' char. The instance comes from evaluating the class member accessor,
// which needs an Evaluator. Without one (or if the class cannot be loaded) the char value
// is returned unchanged. get() is not on the rendering path, so the extra call costs nothing
// while drawing.
static ArrayOf
onOffSwitchStateValue(Evaluator* eval, bool isOn)
{
    static const std::string className = "nelson.lang.OnOffSwitchState";
    if (eval != nullptr && classdefLoadClass(className)) {
        const std::string member = className + (isOn ? ".on" : ".off");
        FunctionDefPtr funcDef = nullptr;
        if (eval->getContext()->lookupFunction(member, funcDef) && funcDef != nullptr) {
            ArrayOfVector result = funcDef->evaluateFunction(eval, ArrayOfVector(), 1);
            if (!result.empty()) {
                return result[0];
            }
        }
    }
    return ArrayOf::characterArray(isOn ? GO_PROPERTY_VALUE_ON_STR : GO_PROPERTY_VALUE_OFF_STR);
}
//=============================================================================
static ArrayOf
onOffPropertyValue(Evaluator* eval, GOGenericProperty* property, const ArrayOf& value)
{
    if (dynamic_cast<GOOnOffProperty*>(property) == nullptr || !value.isRowVectorCharacterArray()) {
        return value;
    }
    const std::wstring text = value.asWideString();
    if (text == GO_PROPERTY_VALUE_ON_STR) {
        return onOffSwitchStateValue(eval, true);
    }
    if (text == GO_PROPERTY_VALUE_OFF_STR) {
        return onOffSwitchStateValue(eval, false);
    }
    return value;
}
//=============================================================================
static ArrayOf
serialDayAsDatetime(Evaluator* eval, const ArrayOf& serialDay)
{
    FunctionDefPtr funcDef = nullptr;
    if (eval != nullptr && eval->getContext()->lookupFunction("datetime", funcDef)
        && funcDef != nullptr) {
        ArrayOfVector args;
        args << serialDay;
        args << ArrayOf::characterArray(L"ConvertFrom");
        args << ArrayOf::characterArray(L"datenum");
        ArrayOfVector result = funcDef->evaluateFunction(eval, args, 1);
        if (!result.empty()) {
            return result[0];
        }
    }
    return serialDay;
}
//=============================================================================
// An axes that was never given interaction options reads the defaults of its kind.
static ArrayOf
defaultInteractionOptions(Evaluator* eval, GraphicsObject* fp, const ArrayOf& value)
{
    auto* axis = dynamic_cast<GOAxis*>(fp);
    FunctionDefPtr funcDef = nullptr;
    const std::string constructor = (axis != nullptr && axis->isPolarAxes())
        ? "PolarAxesInteractionOptions"
        : "CartesianAxesInteractionOptions";
    if (eval != nullptr && eval->getContext()->lookupFunction(constructor, funcDef)
        && funcDef != nullptr) {
        ArrayOfVector result = funcDef->evaluateFunction(eval, ArrayOfVector(), 1);
        if (!result.empty()) {
            return result[0];
        }
    }
    return value;
}
//=============================================================================
// An axes that keeps its default interactions reads the object that stands for them.
static ArrayOf
defaultAxesInteractions(Evaluator* eval, const ArrayOf& value)
{
    FunctionDefPtr funcDef = nullptr;
    if (eval != nullptr && eval->getContext()->lookupFunction("AxesInteraction", funcDef)
        && funcDef != nullptr) {
        ArrayOfVector args;
        args << ArrayOf::characterArray(L"default");
        ArrayOfVector result = funcDef->evaluateFunction(eval, args, 1);
        if (!result.empty()) {
            return result[0];
        }
    }
    return value;
}
//=============================================================================
// The rows of a data tip whose rows were never set: those the chart shows by default.
static ArrayOf
defaultDataTipRows(Evaluator* eval, GraphicsObject* tipTemplate, const ArrayOf& value)
{
    auto* parent = dynamic_cast<GOGObjectsProperty*>(
        tipTemplate->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    GraphicsObject* series = (parent != nullptr && !parent->data().empty())
        ? findGraphicsObject(parent->data()[0], false)
        : nullptr;
    FunctionDefPtr rowConstructor = nullptr;
    FunctionDefPtr concatenate = nullptr;
    if (eval == nullptr || series == nullptr
        || !eval->getContext()->lookupFunction("dataTipTextRow", rowConstructor)
        || !eval->getContext()->lookupFunction("vertcat", concatenate) || rowConstructor == nullptr
        || concatenate == nullptr) {
        return value;
    }
    const std::vector<std::pair<std::wstring, std::wstring>> rows = defaultDataTipRowSpecs(series);
    ArrayOfVector items;
    for (const auto& [label, name] : rows) {
        ArrayOfVector args;
        args << ArrayOf::characterArray(label);
        args << ArrayOf::characterArray(name);
        ArrayOfVector row = rowConstructor->evaluateFunction(eval, args, 1);
        if (row.empty()) {
            return value;
        }
        items << row[0];
    }
    ArrayOfVector result = concatenate->evaluateFunction(eval, items, 1);
    return result.empty() ? value : result[0];
}
//=============================================================================
// A data tip template knows the series it belongs to through its Parent.
static void
attachDataTipTemplate(GraphicsObject* series, const ArrayOf& value)
{
    if (!value.isGraphicsObject() || value.isEmpty()) {
        return;
    }
    const auto* handles = static_cast<const nelson_handle*>(value.dataPointer());
    GraphicsObject* tipTemplate = findGraphicsObject(handles[0], false);
    auto* parent = tipTemplate ? dynamic_cast<GOGObjectsProperty*>(
                                     tipTemplate->findProperty(GO_PARENT_PROPERTY_NAME_STR, false))
                               : nullptr;
    if (parent != nullptr && parent->data().empty()) {
        parent->data(std::vector<int64> { findGraphicsObjectHandle(series) });
    }
}
//=============================================================================
static bool
isTiledLayoutSubplotTextFontSizeMode(GraphicsObject* fp, const std::wstring& propname)
{
    if (!fp || !fp->isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)
        || !StringHelpers::iequals(propname, GO_FONT_SIZE_MODE_PROPERTY_NAME_STR)) {
        return false;
    }
    int64 parentHandle = fp->findGoProperty(GO_PARENT_PROPERTY_NAME_STR);
    GraphicsObject* parent = findGraphicsObject(parentHandle, false);
    return parent && parent->isType(GO_PROPERTY_VALUE_TILED_LAYOUT_STR)
        && fp->findProperty(GO_FONT_SIZE_MODE_PROPERTY_NAME_STR, false);
}
//=============================================================================
static void
checkPropertyAppliesToObject(GraphicsObject* fp, const std::wstring& propname)
{
    if (isPrimitiveMissingProperty(fp, propname)) {
        Error(L"Nelson:graphics:unrecognizedProperty", L"Unrecognized property: %s", propname);
    }
    GOAxis* axis = dynamic_cast<GOAxis*>(fp);
    if (axis && GOAxis::isPolarAxesOnlyProperty(propname) && !axis->isPolarAxes()) {
        Error(L"Nelson:graphics:unrecognizedProperty", L"Unrecognized property: %s", propname);
    }
    if (fp->isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)) {
        if (isTiledLayoutSubplotTextFontSizeMode(fp, propname)) {
            return;
        }
        wstringVector fieldnames = fp->getVisibleFieldnames();
        if (std::find(fieldnames.begin(), fieldnames.end(), propname) == fieldnames.end()) {
            Error(L"Nelson:graphics:unrecognizedProperty", L"Unrecognized property: %s", propname);
        }
    }
}
//=============================================================================
// Children are stored back to front, the painting order. A container that stacks them
// reports the top object first, so the list is reversed on the way out. The stored list
// (GOGObjectsProperty::data()) is left untouched for internal consumers.
static ArrayOf
reverseGraphicsObjectArray(const ArrayOf& children)
{
    if (children.dataClass() != NLS_GO_HANDLE || children.elementCount() < 2) {
        return children;
    }
    const auto* handles = static_cast<const nelson_handle*>(children.dataPointer());
    indexType count = children.elementCount();
    auto* dp = (nelson_handle*)ArrayOf::allocateArrayOf(NLS_GO_HANDLE, count);
    ArrayOf ret = ArrayOf(NLS_GO_HANDLE, Dimensions(count, 1), dp);
    for (indexType k = 0; k < count; ++k) {
        dp[k] = handles[count - 1 - k];
    }
    return ret;
}
//=============================================================================
// Children with HandleVisibility 'off' are excluded from the Children property (only
// allchild/findall expose them). The stored order and the raw handle list
// (GOGObjectsProperty::data()) are left untouched.
static ArrayOf
filterHandleVisibleChildren(const ArrayOf& children)
{
    if (children.dataClass() != NLS_GO_HANDLE || children.isEmpty()) {
        return children;
    }
    const auto* handles = static_cast<const nelson_handle*>(children.dataPointer());
    indexType count = children.elementCount();
    std::vector<int64> kept;
    kept.reserve(count);
    for (indexType k = 0; k < count; ++k) {
        GraphicsObject* child = graphicsObjectFromHandle(handles[k], false);
        if (child && isHandleVisible(child)) {
            kept.push_back(static_cast<int64>(handles[k]));
        }
    }
    if (static_cast<indexType>(kept.size()) == count) {
        return children;
    }
    if (kept.empty()) {
        Dimensions emptyDims(0, 0);
        return ArrayOf::emptyGraphicsObject(GO_CLASS_NAME_GRAPHICS_PLACEHOLDER_STR, emptyDims);
    }
    auto* dp = (nelson_handle*)ArrayOf::allocateArrayOf(NLS_GO_HANDLE, kept.size());
    ArrayOf ret = ArrayOf(NLS_GO_HANDLE, Dimensions(kept.size(), 1), dp);
    for (size_t i = 0; i < kept.size(); ++i) {
        dp[i] = kept[i];
    }
    return ret;
}
//=============================================================================
// A chart stands for its host axes and its colorbar in a Children list.
static ArrayOf
presentChartsInArray(const ArrayOf& children)
{
    if (children.dataClass() != NLS_GO_HANDLE || children.isEmpty()) {
        return children;
    }
    const auto* handles = static_cast<const nelson_handle*>(children.dataPointer());
    const indexType count = children.elementCount();
    std::vector<int64> stored(handles, handles + count);
    std::vector<int64> presented = presentCharts(stored);
    if (presented == stored) {
        return children;
    }
    auto* dp = (nelson_handle*)ArrayOf::allocateArrayOf(NLS_GO_HANDLE, presented.size());
    ArrayOf ret = ArrayOf(NLS_GO_HANDLE, Dimensions(presented.size(), 1), dp);
    for (size_t k = 0; k < presented.size(); ++k) {
        dp[k] = presented[k];
    }
    return ret;
}
//=============================================================================
static ArrayOf
propertyValueForUser(
    Evaluator* eval, GraphicsObject* fp, GOGenericProperty* property, const std::wstring& propname)
{
    // a data tip follows the data of its series
    if (auto* tip = dynamic_cast<GODataTip*>(fp)) {
        tip->refresh();
    }
    // A hosted chart is drawn in an axes: its Parent is the container of that axes.
    if (isHostedChart(fp) && StringHelpers::iequals(propname, GO_PARENT_PROPERTY_NAME_STR)) {
        GraphicsObject* host = fp->getParentAxis();
        GOGenericProperty* hostParent
            = host ? host->findProperty(GO_PARENT_PROPERTY_NAME_STR, false) : nullptr;
        if (hostParent) {
            return hostParent->get();
        }
    }
    // InnerPosition of an axes names its Position, which the axes fits to its decorations;
    // an app axes keeps its own plot box inside its Position.
    if (StringHelpers::iequals(propname, GO_INNER_POSITION_PROPERTY_NAME_STR)) {
        GOAxis* axis = dynamic_cast<GOAxis*>(fp);
        if (axis && !axis->usesUiAxesLayout()) {
            return axis->findProperty(GO_POSITION_PROPERTY_NAME_STR)->get();
        }
    }
    // The boxes of a heatmap are the boxes of the axes that draws it; the outer one is
    // the box given to the chart, before its colorbar took room.
    if (fp->isType(GO_PROPERTY_VALUE_HEATMAP_STR) && fp->getParentAxis()) {
        GraphicsObject* host = fp->getParentAxis();
        if (StringHelpers::iequals(propname, GO_POSITION_PROPERTY_NAME_STR)
            || StringHelpers::iequals(propname, GO_INNER_POSITION_PROPERTY_NAME_STR)) {
            return host->findProperty(GO_POSITION_PROPERTY_NAME_STR)->get();
        }
        if (StringHelpers::iequals(propname, GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR)) {
            return host->findProperty(GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR)->get();
        }
        if (StringHelpers::iequals(propname, GO_OUTER_POSITION_PROPERTY_NAME_STR)) {
            std::vector<double> outer;
            if (axesLayoutBaseOuterPosition(host, outer) && outer.size() == 4) {
                return ArrayOf::doubleRowVector(outer);
            }
            return host->findProperty(GO_OUTER_POSITION_PROPERTY_NAME_STR)->get();
        }
    }
    // An implicit function line reports the vertices of its curve, not the grid it samples.
    if (auto* implicitLine = dynamic_cast<GOImplicitFunctionLine*>(fp)) {
        const bool isX = StringHelpers::iequals(propname, GO_X_DATA_PROPERTY_NAME_STR);
        const bool isY = StringHelpers::iequals(propname, GO_Y_DATA_PROPERTY_NAME_STR);
        const bool isZ = StringHelpers::iequals(propname, GO_Z_DATA_PROPERTY_NAME_STR);
        if (isX || isY || isZ) {
            std::vector<double> xs, ys;
            implicitLine->curveVertices(xs, ys);
            if (isZ) {
                for (double& x : xs) {
                    x = std::isnan(x) ? x : 0.;
                }
            }
            return ArrayOf::doubleRowVector(isY ? ys : xs);
        }
    }
    ArrayOf value = property->get();
    // A function surface reports its vertices as one row, listed column by column.
    if ((fp->isType(GO_PROPERTY_VALUE_FUNCTION_SURFACE_STR)
            || fp->isType(GO_PROPERTY_VALUE_PARAMETERIZED_FUNCTION_SURFACE_STR))
        && (StringHelpers::iequals(propname, GO_X_DATA_PROPERTY_NAME_STR)
            || StringHelpers::iequals(propname, GO_Y_DATA_PROPERTY_NAME_STR)
            || StringHelpers::iequals(propname, GO_Z_DATA_PROPERTY_NAME_STR))
        && !value.isEmpty()) {
        ArrayOf row(value);
        Dimensions rowDims(1, value.elementCount());
        row.reshape(rowDims);
        return row;
    }
    // A ruler keeps its ReferenceDate as a serial day number and shows it as a datetime.
    if (StringHelpers::iequals(propname, GO_REFERENCE_DATE_PROPERTY_NAME_STR)
        && value.isDoubleType() && value.isScalar()) {
        return serialDayAsDatetime(eval, value);
    }
    // Data and limits along an axis of datetime, duration or categorical values.
    value = GraphicsGateway::rulerTypedPropertyValue(eval, fp, propname, value);
    if (StringHelpers::iequals(propname, GO_DATA_TIP_TEMPLATE_PROPERTY_NAME_STR)) {
        attachDataTipTemplate(fp, value);
    }
    if (value.isEmpty() && fp->getType() == L"datatiptemplate"
        && StringHelpers::iequals(propname, GO_DATA_TIP_ROWS_PROPERTY_NAME_STR)) {
        return defaultDataTipRows(eval, fp, value);
    }
    if (value.isEmpty() && dynamic_cast<GOAxis*>(fp) != nullptr
        && StringHelpers::iequals(propname, GO_INTERACTION_OPTIONS_PROPERTY_NAME_STR)) {
        return defaultInteractionOptions(eval, fp, value);
    }
    if (dynamic_cast<GOAxis*>(fp) != nullptr
        && StringHelpers::iequals(propname, GO_INTERACTIONS_PROPERTY_NAME_STR)
        && !axesInteractionSet(fp).custom) {
        return defaultAxesInteractions(eval, value);
    }
    if (fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)
        && StringHelpers::iequals(propname, GO_CURRENT_AXES_PROPERTY_NAME_STR)) {
        return presentChartsInArray(value);
    }
    if (StringHelpers::iequals(propname, GO_CHILDREN_PROPERTY_NAME_STR)) {
        value = presentChartsInArray(value);
        if (stacksChildren(fp)) {
            value = reverseGraphicsObjectArray(value);
        }
        value = filterHandleVisibleChildren(value);
        return value;
    }
    return onOffPropertyValue(eval, property, value);
}
//=============================================================================
// Properties stored as plain values or handles: reading them never needs the deferred
// axes state (a read on the text or the ruler itself settles it).
static bool
isAxesStateIndependentProperty(const std::wstring& name)
{
    if (isAxesTextHandleProperty(name)) {
        return true;
    }
    return name == GO_COLOR_ORDER_PROPERTY_NAME_STR
        || name == GO_COLOR_ORDER_INDEX_PROPERTY_NAME_STR
        || name == GO_LINE_STYLE_ORDER_PROPERTY_NAME_STR
        || name == GO_LINE_STYLE_ORDER_INDEX_PROPERTY_NAME_STR
        || name == GO_USER_DATA_PROPERTY_NAME_STR || name == GO_TAG_PROPERTY_NAME_STR
        || name == GO_NEXT_PLOT_PROPERTY_NAME_STR || name == GO_NEXT_SERIES_INDEX_PROPERTY_NAME_STR
        || name == GO_TYPE_PROPERTY_NAME_STR || name == GO_PARENT_PROPERTY_NAME_STR
        || name == GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR || name == GO_VISIBLE_PROPERTY_NAME_STR
        || name == GO_BUSY_ACTION_PROPERTY_NAME_STR || name == GO_INTERRUPTIBLE_PROPERTY_NAME_STR
        || name == GO_HIT_TEST_PROPERTY_NAME_STR || name == GO_PICKABLE_PARTS_PROPERTY_NAME_STR
        || name == GO_SELECTED_PROPERTY_NAME_STR || name == GO_SELECTION_HIGHLIGHT_PROPERTY_NAME_STR
        || name == GO_CLIPPING_PROPERTY_NAME_STR || name == GO_BUTTON_DOWN_FCN_PROPERTY_NAME_STR
        || name == GO_CREATE_FCN_PROPERTY_NAME_STR || name == GO_DELETE_FCN_PROPERTY_NAME_STR
        || name == GO_BOX_PROPERTY_NAME_STR || name == GO_LAYER_PROPERTY_NAME_STR
        || name == GO_X_AXIS_SCALE_KIND_PROPERTY_NAME_STR
        || name == GO_Y_AXIS_SCALE_KIND_PROPERTY_NAME_STR
        || name == GO_Z_AXIS_SCALE_KIND_PROPERTY_NAME_STR || name == GO_X_AXIS_PROPERTY_NAME_STR
        || name == GO_Y_AXIS_PROPERTY_NAME_STR || name == GO_Z_AXIS_PROPERTY_NAME_STR
        || name == GO_YY_AXIS_PROPERTY_NAME_STR || name == GO_Y_AXIS_LOCATION_PROPERTY_NAME_STR;
}
//=============================================================================
// A title or a label read from its axes exists for the user from then on, a font read
// from a text fixes the units of its size, and a label reads its Position where it is.
static void
noteUserRead(GraphicsObject* fp, const std::wstring& name)
{
    if (GOAxis* axis = dynamic_cast<GOAxis*>(fp)) {
        if (name == GO_TITLE_PROPERTY_NAME_STR || name == GO_SUBTITLE_PROPERTY_NAME_STR
            || name == GO_X_LABEL_PROPERTY_NAME_STR || name == GO_Y_LABEL_PROPERTY_NAME_STR
            || name == GO_Z_LABEL_PROPERTY_NAME_STR) {
            axis->markTextReachedByUser(name);
        } else if (name == GO_OUTER_POSITION_PROPERTY_NAME_STR) {
            // the outer box of a plot box placed by its Position follows its decorations
            axis->refreshOuterPositionFromPosition();
        }
        return;
    }
    GOText* text = dynamic_cast<GOText*>(fp);
    if (!text) {
        return;
    }
    if (name == GO_POSITION_PROPERTY_NAME_STR) {
        // a ruler label reports where its axes draws it
        text->refreshAutoLabelPosition();
    } else if (name == GO_FONT_SIZE_PROPERTY_NAME_STR || name == GO_FONT_UNITS_PROPERTY_NAME_STR) {
        text->settleFontSize();
    }
}
//=============================================================================
// Value of a property of one graphics object as get returns it.
static ArrayOf
handlePropertyValue(Evaluator* eval, nelson_handle handle, const std::wstring& requestedPropname)
{
    GraphicsObject* fp = graphicsObjectFromHandle(handle, true);
    if (GOAxis* axis = dynamic_cast<GOAxis*>(fp)) {
        if (!isAxesStateIndependentProperty(requestedPropname)) {
            axis->updateStateIfDirty();
        } else if (isAxesTextHandleProperty(requestedPropname) && axis->isStateDirty()) {
            // a title or a label deleted since the last update is made again first
            axis->ensureTextSubObjects();
        }
    } else {
        settleAxesStateFor(fp);
    }
    if (handle == HANDLE_ROOT_OBJECT) {
        GORoot* root = static_cast<GORoot*>(fp);
        ArrayOf defaultValue;
        if (root->getDefaultProperty(requestedPropname, defaultValue)) {
            return defaultValue;
        }
    } else if (requestedPropname.rfind(L"Default", 0) == 0 && canHoldDefaultProperties(fp)
        && !fp->haveProperty(requestedPropname)) {
        ArrayOf defaultValue;
        if (getHeldDefaultProperty(fp, requestedPropname, defaultValue)) {
            return defaultValue;
        }
    }
    // Resolves an abbreviated name (get(gcf,'Pos')) like set() does. Each object has its
    // own property set, so this runs per handle.
    std::wstring propname = referenceHiddenAliasTarget(
        fp->getType(), fp->resolvePartialPropertyName(requestedPropname));
    checkPropertyAppliesToObject(fp, propname);
    noteUserRead(fp, propname);
    return propertyValueForUser(eval, fp, fp->findProperty(propname), propname);
}
//=============================================================================
ArrayOfVector
Nelson::GraphicsGateway::graphics_object_getBuiltin(
    Evaluator* eval, int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1, 2);
    ArrayOf paramGo1 = argIn[0];
    if (paramGo1.dataClass() != NLS_GO_HANDLE) {
        Error(L"Nelson:graphics:expectedGraphicsObject:graphicsObjectExpected",
            L"graphics_object expected.");
    }
    Dimensions dims1 = paramGo1.dimensions();
    auto* ptrGO1 = (nelson_handle*)paramGo1.dataPointer();
    ArrayOfVector retval;
    if (argIn.size() == 1) {
        if (!paramGo1.isScalar()) {
            Error(L"Nelson:graphics:expectedScalarGraphicsObject",
                L"Scalar graphics object expected.");
        }
        GraphicsObject* fp = graphicsObjectFromHandle(ptrGO1[0], true);
        // The attach path defers the computed state (limits, ticks, DataLimits), so flush it
        // before any property is read back.
        if (GOAxis* axis = dynamic_cast<GOAxis*>(fp)) {
            axis->updateStateIfDirty();
        } else {
            settleAxesStateFor(fp);
        }
        wstringVector fieldnames = fp->getVisibleFieldnames();
        ArrayOfVector values;
        values.reserve(fieldnames.size());
        for (const auto& name : fieldnames) {
            noteUserRead(fp, name);
            values << propertyValueForUser(eval, fp, fp->findProperty(name), name);
        }
        retval << ArrayOf::structScalar(fieldnames, values);
        return retval;
    }
    // one name or a cell of names
    wstringVector names;
    const bool nameList = argIn[1].isCell();
    if (nameList) {
        names = argIn[1].asWideStringVector();
    } else {
        names.push_back(argIn[1].asWideString());
    }
    const indexType count = dims1.elementCount();
    if (!nameList && count == 1) {
        retval << handlePropertyValue(eval, ptrGO1[0], names[0]);
        return retval;
    }
    if (count == 0 && !nameList) {
        retval << ArrayOf::empty();
        return retval;
    }
    // a value per handle and name, handles down the rows
    const indexType nbNames = static_cast<indexType>(names.size());
    if (count == 0) {
        retval << ArrayOf::emptyCell(Dimensions(0, nbNames));
        return retval;
    }
    ArrayOf* elements
        = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, count * nbNames));
    for (indexType j = 0; j < nbNames; ++j) {
        for (indexType k = 0; k < count; ++k) {
            elements[k + j * count] = handlePropertyValue(eval, ptrGO1[k], names[j]);
        }
    }
    retval << ArrayOf(NLS_CELL_ARRAY, Dimensions(count, nbNames), elements);
    return retval;
}
//=============================================================================
//=============================================================================
// A ruler, a label or a child reads the state its axes computes: an axes edit only flags
// the axes, so its state is settled first.
static void
settleAxesStateFor(GraphicsObject* fp)
{
    if (fp == nullptr) {
        return;
    }
    GOAxis* axis = nullptr;
    if (GORuler* ruler = dynamic_cast<GORuler*>(fp)) {
        axis = dynamic_cast<GOAxis*>(findGraphicsObject(ruler->getAxisHandle(), false));
    } else {
        axis = fp->getParentAxis();
    }
    if (axis != nullptr) {
        axis->updateStateIfDirty();
        return;
    }
    // a legend or a colorbar follows the axes of its figure; the figure, the root and the
    // ui components and containers hold nothing computed from the axes
    if (dynamic_cast<GOFigure*>(fp) != nullptr || fp->isType(GO_PROPERTY_VALUE_ROOT_STR)
        || fp->getType().rfind(L"ui", 0) == 0) {
        return;
    }
    GOFigure* figure = fp->getParentFigure();
    if (figure != nullptr) {
        figure->settleDirtyAxes();
    }
}
//=============================================================================
// The title and the labels of an axes, which the axes makes again when one is deleted.
static bool
isAxesTextHandleProperty(const std::wstring& name)
{
    return name == GO_TITLE_PROPERTY_NAME_STR || name == GO_SUBTITLE_PROPERTY_NAME_STR
        || name == GO_X_LABEL_PROPERTY_NAME_STR || name == GO_Y_LABEL_PROPERTY_NAME_STR
        || name == GO_Z_LABEL_PROPERTY_NAME_STR;
}
//=============================================================================
