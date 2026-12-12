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
#include <unordered_set>
#include <utility>
#include "GOBrushData.hpp"
#include "graphics_object_setBuiltin.hpp"
#include "GORulerTypedValues.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOPropertyValueRules.hpp"
#include "GOChartDecorators.hpp"
#include "GOReferenceHiddenProperties.hpp"
#include "GraphicsObject.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "NelsonException.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOAnnotation.hpp"
#include "GOAxis.hpp"
#include "GOAxesLayoutManager.hpp"
#include "GOFigure.hpp"
#include "GOHelpers.hpp"
#include "FindObj.hpp"
#include "SizeChangedDispatcher.hpp"
#include "GORoot.hpp"
#include "GOHeldDefaultProperties.hpp"
#include "InputOutputArgumentsCheckers.hpp"
#include "GOFiguresManager.hpp"
#include "GOTiledChartLayout.hpp"
#include "GOColorBar.hpp"
#include "GORuler.hpp"
#include "GOLegend.hpp"
#include "GOMenuBuilder.hpp"
#include "GOScalarLogicalProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOVectorProperty.hpp"
#include "StringHelpers.hpp"
#include "UIParentRules.hpp"
#include "GOThemeColors.hpp"
#include "Evaluator.hpp"
#include "FunctionDef.hpp"
#include "NelsonConfiguration.hpp"
#include "ClassName.hpp"
#include "GOPrivateFunctions.hpp"
#include "GraphicsLinks.hpp"
#include "GOReferenceSurfaceMask.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
static void
setChildren(GraphicsObject* fp, ArrayOf childrenToAdd);
static ArrayOf
withHiddenChildrenKept(GraphicsObject* fp, const ArrayOf& given, const std::vector<int64>& stored);
static bool
isDecorationOf(GraphicsObject* fp, int64 handle);
static void
raiseCurrentAxes(GraphicsObject* fig);
//=============================================================================
static void
addChildReference(go_handle parentHandle, go_handle childHandle);
//=============================================================================
static void
removeChildReference(go_handle parentHandle, go_handle childHandle);
//=============================================================================
static void
setParent(GraphicsObject* fp, ArrayOf newParent);
//=============================================================================
static void
setHeatmapParent(GraphicsObject* fp, go_handle goNewParent, ArrayOf newParent);
//=============================================================================
static bool
setTiledLayoutProperty(GraphicsObject* fp, const std::wstring& propname, ArrayOf value);
//=============================================================================
static void
updateParentTiledLayoutIfNeeded(GraphicsObject* fp);
//=============================================================================
static bool
setObjectReferenceProperty(GraphicsObject* fp, const std::wstring& propname, ArrayOf value);
//=============================================================================
static bool
sameObjectReferences(const std::vector<int64>& handles, const ArrayOf& value);
//=============================================================================
static void
setContextMenuProperty(GraphicsObject* fp, ArrayOf value);
//=============================================================================
static void
checkPropertyAppliesToObject(GraphicsObject* fp, const std::wstring& propname);
//=============================================================================
static void
checkVisiblePropertyAppliesToObject(GraphicsObject* fp, const std::wstring& propname);
//=============================================================================
static std::wstring
canonicalObjectPropertyName(GraphicsObject* fp, const std::wstring& requested);
//=============================================================================
static std::wstring
themeNameFromValue(const ArrayOf& value);
//=============================================================================
static bool
isReplaceableTextReferenceProperty(const std::wstring& propname);
//=============================================================================
static bool
isTiledLayoutSubplotTextFontSizeMode(GraphicsObject* fp, const std::wstring& propname);
//=============================================================================
static void
deleteReplacedTextObjects(
    const std::vector<int64>& oldHandles, const std::vector<int64>& newHandles);
//=============================================================================
static bool
propertyValueAlreadySet(GOGenericProperty* hp, const ArrayOf& value);
//=============================================================================
static bool
isGridModeSetAfterValue(const std::wstring& propname, const ArrayOf& value,
    const std::vector<std::wstring>& namesSetInCall);
static bool
pointerSetInCall(const std::vector<std::wstring>& namesSetInCall);
//=============================================================================
static bool
stringPropertyAlreadySet(GOGenericProperty* hp, const ArrayOf& value);
//=============================================================================
static bool
vectorPropertyAlreadySet(GOGenericProperty* hp, const ArrayOf& value);
//=============================================================================
static bool
logicalPropertyAlreadySet(GOGenericProperty* hp, const ArrayOf& value);
//=============================================================================
static bool
gobjectsPropertyAlreadySet(GOGenericProperty* hp, const ArrayOf& value);
//=============================================================================
static ArrayOfVector
graphics_object_set_introspection(const ArrayOfVector& argIn);
//=============================================================================
static GraphicsObject*
resolveGraphicsObject(nelson_handle handle);
//=============================================================================
static bool
isLimitModeRequest(GraphicsObject* fp, const std::wstring& propname, const ArrayOf& value,
    const std::wstring& mode);
//=============================================================================
static bool
canMoveAutoLimits(const std::wstring& propname);
//=============================================================================
static bool
hasAutoLimits(GOAxis* axis);
//=============================================================================
static bool
isLimitsContributor(GOAxis* axis, GraphicsObject* object);
//=============================================================================
static bool
isPolarGridProperty(const std::wstring& propname);
//=============================================================================
static void
refreshPolarGrid(
    GraphicsObject* axisObject, bool onlyOnNewLimits = false, bool restyleOnly = false);
static bool
isPolarGridRestyleProperty(const std::wstring& propname);
static bool
movesPolarAutoLimits(GraphicsObject* fp, const std::wstring& propname);
static bool
isPolarStateSync(const std::wstring& propname, const ArrayOf& value);
//=============================================================================
static bool
isHeatmapChartProperty(const std::wstring& propname);
//=============================================================================
static bool
isChartHostProperty(GraphicsObject* fp, const std::wstring& propname);
//=============================================================================
static GraphicsObject*
chartFromValue(const ArrayOf& value);
//=============================================================================
static ArrayOf
chartsAsStoredChildren(GraphicsObject* fp, const ArrayOf& children);
//=============================================================================
static void
refreshHeatmapChart(GraphicsObject* chartObject);
//=============================================================================
static bool
isWordCloudChartProperty(const std::wstring& propname);
//=============================================================================
static bool
isBubbleCloudChartProperty(const std::wstring& propname);
static bool
isParallelPlotChartProperty(const std::wstring& propname);
static bool
isScatterHistogramLayoutProperty(const std::wstring& propname);
//=============================================================================
static std::string
chartRefreshFunctionName(GraphicsObject* fp, const std::wstring& propname);
static void
refreshChartByFunction(GraphicsObject* chartObject, const std::string& functionName);
//=============================================================================
static ArrayOf
choicesCellFromProperty(GraphicsObject* fp, const std::wstring& propname);
//=============================================================================
static std::vector<ArrayOfVector>
expandNameValueArguments(const ArrayOfVector& argIn, indexType nbHandles);
//=============================================================================
static void
appendStructPairs(const ArrayOf& value, std::vector<ArrayOfVector>& pairsPerHandle);
//=============================================================================
static void
appendCellPairs(
    const ArrayOf& names, const ArrayOf& values, std::vector<ArrayOfVector>& pairsPerHandle);
//=============================================================================
static bool
isTextArgument(const ArrayOf& value);
//=============================================================================
static void
repaintOrDefer(GOFigure* fig, bool defer, std::vector<int64>& figuresToRepaint);
//=============================================================================
static void
checkTableChartGroupData(GraphicsObject* fp, const std::wstring& propname);
//=============================================================================
static bool
isDeferredAxesUpdate(GraphicsObject* fp, const std::vector<std::wstring>& namesSetInCall);
//=============================================================================
static void
settleAxesBeforeImmediateEdit(GraphicsObject* fp, const ArrayOfVector& pairs);
//=============================================================================
// True while a chart drawn by .m code is drawn again by its refresh function.
static bool chartRefreshInProgress = false;
//=============================================================================
ArrayOfVector
graphics_object_setBuiltin(int nLhs, const ArrayOfVector& argIn)
{
    nargincheck(argIn, 1);

    if (!argIn[0].isGraphicsObject()) {
        Error(L"Nelson:graphics:expectedGraphicsObject:expectedGraphicsObjectS",
            L"Expected graphics object(s).");
    }
    // One- and two-argument introspection forms: set(h) returns a struct whose
    // fields are the settable properties (values are the cell arrays of allowed
    // enumerated choices, empty for free-form ones); set(h, 'Prop') returns the
    // cell array of allowed choices for that property.
    const bool isQueryForm = argIn.size() == 2
        && (argIn[1].isRowVectorCharacterArray() || argIn[1].isScalarStringArray());
    if (argIn.size() == 1 || isQueryForm) {
        return graphics_object_set_introspection(argIn);
    }
    nelson_handle* gobjects = (nelson_handle*)(argIn[0].dataPointer());
    indexType nbElements = argIn[0].elementCount();
    // A resize made by this call runs its SizeChangedFcn before the call returns.
    SizeChangedScope sizeChangedScope;
    // Struct and name/value cell forms expand to one name/value list per handle.
    const std::vector<ArrayOfVector> pairsPerHandle = expandNameValueArguments(argIn, nbElements);
    // Objects set together repaint their figure once, after the last of them: a repaint
    // also lays out every legend of the figure.
    const bool deferRepaint = nbElements > 1;
    std::vector<int64> figuresToRepaint;
    for (indexType k = 0; k < nbElements; k++) {
        ArrayOfVector pairs = pairsPerHandle[k];
        GraphicsObject* fp = nullptr;
        if (gobjects[k] == HANDLE_ROOT_OBJECT) {
            fp = getGraphicsRootObject();
        } else if (gobjects[k] >= HANDLE_OFFSET_OBJECT) {
            fp = findGraphicsObject(gobjects[k]);
        } else {
            fp = static_cast<GraphicsObject*>(findGOFigure(gobjects[k]));
        }
        if (!fp) {
            Error(L"Nelson:graphics:invalidHandle", L"Invalid handle.");
        }
        settleAxesBeforeImmediateEdit(fp, pairs);
        // UserData never affects the object state. The cycling indexes do: set by the user,
        // they stop the automatic series cycle of the axes.
        const std::wstring singlePropertyName = pairs.size() == 2
            ? canonicalObjectPropertyName(fp, pairs[0].asWideString())
            : std::wstring();
        const bool userDataOnlyUpdate = singlePropertyName == GO_USER_DATA_PROPERTY_NAME_STR;
        size_t ptr = 0;
        bool objectChanged = false;
        std::vector<std::pair<GOGenericProperty*, ArrayOf>> savedPropertyValues;
        // A child edit can move the automatic limits of its axes.
        GOAxis* limitsOwner = fp->getParentAxis();
        bool limitsAffected = false;
        bool autoLimitsRequested = false;
        bool polarGridRefreshNeeded = false;
        // only colors, alphas and line styles of the grid lines changed
        bool polarGridRestyleOnly = true;
        bool polarLimitsRefreshNeeded = false;
        bool polarStateSync = false;
        bool heatmapRefreshNeeded = false;
        std::string chartRefreshFunction;
        std::wstring axesBoxPropertySet;
        bool axesOuterPositionSet = false;
        std::vector<std::wstring> namesSetInCall;
        bool childrenSet = false;
        bool currentAxesSet = false;
        std::vector<std::wstring> gridModesForcedAuto;
        // a property that a line or a surface made by line() or surface() does not have
        // stops the call before any value is applied
        for (size_t k = ptr; isPrimitiveGraphicsObject(fp) && k + 1 < pairs.size(); k += 2) {
            if (!pairs[k].isRowVectorCharacterArray() && !pairs[k].isScalarStringArray()) {
                continue;
            }
            std::wstring name = canonicalObjectPropertyName(fp, pairs[k].asWideString());
            if (isPrimitiveMissingProperty(fp, name)) {
                RaiseError(formatI18nMessage(
                               Nelson::resolveMessageTemplate(L"Nelson:graphics:gotErrorProperty",
                                   L"Got error for property: %s"),
                               name)
                        + L"\n"
                        + formatI18nMessage(
                            Nelson::resolveMessageTemplate(L"Nelson:graphics:unrecognizedProperty",
                                L"Unrecognized property: %s"),
                            name),
                    L"Nelson:graphics:propertyError");
            }
        }
        while (ptr + 1 < pairs.size()) {
            std::wstring propname = pairs[ptr].asWideString();
            if (fp->isType(GO_PROPERTY_VALUE_ROOT_STR)
                && static_cast<GORoot*>(fp)->isDefaultPropertyName(propname)) {
                static_cast<GORoot*>(fp)->setDefaultProperty(propname, pairs[ptr + 1]);
                objectChanged = true;
            } else if (propname.rfind(L"Default", 0) == 0 && canHoldDefaultProperties(fp)
                && !fp->haveProperty(propname)) {
                // a default for the objects created inside: the holder itself does not change
                setHeldDefaultProperty(fp, propname, pairs[ptr + 1]);
            } else {
                propname = canonicalObjectPropertyName(fp, propname);
                // a datetime, duration or categorical value is stored as numbers
                pairs[ptr + 1] = rulerNumericPropertyValue(
                    static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator()),
                    fp, propname, pairs[ptr + 1]);
                checkPropertyValueRules(fp, propname, pairs[ptr + 1]);
                checkTableChartGroupData(fp, propname);
                currentAxesSet = currentAxesSet || propname == GO_CURRENT_AXES_PROPERTY_NAME_STR;
                if (fp->isType(GO_PROPERTY_VALUE_ROOT_STR)
                    && propname == GO_CURRENT_FIGURE_PROPERTY_NAME_STR) {
                    static_cast<GORoot*>(fp)->setCurrentFigureProperty(pairs[ptr + 1]);
                    objectChanged = true;
                } else if (fp->isType(GO_PROPERTY_VALUE_ROOT_STR)
                    && propname == GO_PARENT_PROPERTY_NAME_STR) {
                    if (!pairs[ptr + 1].isEmpty()) {
                        Error(L"Nelson:set:invalidRootParent", L"Invalid root parent.");
                    }
                } else if (propname == GO_CHILDREN_PROPERTY_NAME_STR) {
                    setChildren(fp, pairs[ptr + 1]);
                    objectChanged = true;
                    childrenSet = true;
                } else if (propname == GO_PARENT_PROPERTY_NAME_STR) {
                    setParent(fp, pairs[ptr + 1]);
                    objectChanged = true;
                    // The colorbar of a moved heatmap is rebuilt in the new container.
                    heatmapRefreshNeeded
                        = heatmapRefreshNeeded || fp->isType(GO_PROPERTY_VALUE_HEATMAP_STR);
                } else if (fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)
                    && propname == GO_CURRENT_AXES_PROPERTY_NAME_STR
                    && chartFromValue(pairs[ptr + 1])) {
                    // A chart made current: the axes that draws it is the stored current axes.
                    GraphicsObject* chart = chartFromValue(pairs[ptr + 1]);
                    ArrayOfVector hostArguments;
                    hostArguments << argIn[0];
                    hostArguments << ArrayOf::characterArray(propname);
                    hostArguments << graphicsObjectHandle(
                        findGraphicsObjectHandle(chart->getParentAxis()));
                    graphics_object_setBuiltin(0, hostArguments);
                } else if (isChartHostProperty(fp, propname)) {
                    // The position given to a heatmap is applied to the axes that draws it,
                    // which validates it, then kept by the chart.
                    ArrayOfVector hostArguments;
                    hostArguments << graphicsObjectHandle(
                        findGraphicsObjectHandle(fp->getParentAxis()));
                    // the inner box of a chart is its plot box: kept as given, like Position
                    hostArguments << ArrayOf::characterArray(
                        propname == GO_INNER_POSITION_PROPERTY_NAME_STR
                            ? std::wstring(GO_POSITION_PROPERTY_NAME_STR)
                            : propname);
                    hostArguments << pairs[ptr + 1];
                    graphics_object_setBuiltin(0, hostArguments);
                    fp->findProperty(propname)->set(pairs[ptr + 1]);
                    objectChanged = true;
                } else if (fp->getType() == GO_PROPERTY_VALUE_TILED_LAYOUT_STR) {
                    objectChanged
                        = setTiledLayoutProperty(fp, propname, pairs[ptr + 1]) || objectChanged;
                } else {
                    try {
                        checkPropertyAppliesToObject(fp, propname);
                        checkVisiblePropertyAppliesToObject(fp, propname);
                        GOGenericProperty* hp = fp->findProperty(propname);
                        if (hp) {
                            if (fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)
                                && propname == GO_THEME_PROPERTY_NAME_STR) {
                                static_cast<GOFigure*>(fp)->setTheme(
                                    themeNameFromValue(pairs[ptr + 1]), true);
                            } else if (fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)
                                && propname == GO_THEME_MODE_PROPERTY_NAME_STR) {
                                static_cast<GOFigure*>(fp)->setThemeMode(
                                    pairs[ptr + 1].asWideString());
                            } else if (!fp->isWritable(propname) && fp->haveProperty(propname)) {
                                // A nested assignment such as l.Title.String = 'x' does not
                                // write the handle back (the interpreter skips it), so any
                                // set of a read-only property is an error.
                                Error(L"Nelson:graphics:readOnlyProperty",
                                    L"Property is read-only: %s", propname);
                            }
                            if (propname == GO_INTERACTION_OPTIONS_PROPERTY_NAME_STR
                                && dynamic_cast<GOAxis*>(fp) != nullptr) {
                                const std::string optionsClass = ClassName(pairs[ptr + 1]);
                                if (!pairs[ptr + 1].isScalar()
                                    || (optionsClass != "CartesianAxesInteractionOptions"
                                        && optionsClass != "PolarAxesInteractionOptions")) {
                                    Error(L"Nelson:graphics:invalidInteractionOptions",
                                        L"Interaction options object expected.");
                                }
                            }
                            if (propname == GO_DATA_TIP_ROWS_PROPERTY_NAME_STR
                                && !pairs[ptr + 1].isEmpty()
                                && ClassName(pairs[ptr + 1])
                                    != "nelson.graphics.datatip.DataTipTextRow") {
                                Error(L"Nelson:graphics:invalidDataTipRows",
                                    L"DataTipRows must be an array of dataTipTextRow values.");
                            }
                            if (propname == GO_CONTEXT_MENU_PROPERTY_NAME_STR) {
                                setContextMenuProperty(fp, pairs[ptr + 1]);
                                objectChanged = true;
                            } else if (isReplaceableTextReferenceProperty(propname)
                                && dynamic_cast<GOGObjectsProperty*>(hp)) {
                                objectChanged
                                    = setObjectReferenceProperty(fp, propname, pairs[ptr + 1])
                                    || objectChanged;
                            } else if (!(fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)
                                           && (propname == GO_THEME_PROPERTY_NAME_STR
                                               || propname == GO_THEME_MODE_PROPERTY_NAME_STR))) {
                                // An explicit set must still flip a companion
                                // <Name>Mode property from auto to manual, even
                                // when the stored value does not change.
                                if (isGridModeSetAfterValue(
                                        propname, pairs[ptr + 1], namesSetInCall)) {
                                    gridModesForcedAuto.push_back(propname);
                                }
                                namesSetInCall.push_back(propname);
                                markThemeColorSetByUser(fp, propname);
                                if (isPolarStateSync(propname, pairs[ptr + 1])) {
                                    polarStateSync = true;
                                }
                                std::wstring modePropertyName = propname + L"Mode";
                                bool flipsAutoMode = fp->haveProperty(modePropertyName)
                                    && fp->isAuto(modePropertyName);
                                const bool valueAlreadySet
                                    = propertyValueAlreadySet(hp, pairs[ptr + 1]);
                                // A bin count or width fixes the bins even at its current value;
                                // a bin limits mode is checked against the bin counts mode.
                                // A legend visibility given to a parallel plot stops it from
                                // following the groups.
                                const bool appliedAtSameValue
                                    = propname == GO_TITLE_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR
                                    || (fp->isType(GO_PROPERTY_VALUE_PARALLEL_PLOT_STR)
                                        && propname == GO_LEGEND_VISIBLE_PROPERTY_NAME_STR)
                                    || (fp->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR)
                                        && (propname == GO_NUM_BINS_PROPERTY_NAME_STR
                                            || propname == GO_BIN_WIDTH_PROPERTY_NAME_STR
                                            || propname == GO_BIN_LIMITS_MODE_PROPERTY_NAME_STR));
                                if (valueAlreadySet
                                    && isLimitModeRequest(
                                        fp, propname, pairs[ptr + 1], GO_PROPERTY_VALUE_AUTO_STR)) {
                                    autoLimitsRequested = true;
                                }
                                // an automatic limit made manual keeps the value it shows,
                                // computed first when the axes are not up to date
                                if (isLimitModeRequest(
                                        fp, propname, pairs[ptr + 1], GO_PROPERTY_VALUE_MANUAL_STR)
                                    && fp->isAuto(propname)) {
                                    static_cast<GOAxis*>(fp)->updateStateIfDirty();
                                }
                                if (!valueAlreadySet || flipsAutoMode || appliedAtSameValue) {
                                    savedPropertyValues.emplace_back(hp, hp->get());
                                    hp->set(pairs[ptr + 1]);
                                    markReferenceHiddenModeManual(fp, propname);
                                    if (propname == GO_VIEW_PROPERTY_NAME_STR
                                        && dynamic_cast<GOAxis*>(fp)) {
                                        // a View set by hand gives the camera back to the view
                                        static_cast<GOAxis*>(fp)->resetCameraModes();
                                    }
                                    if (propname == GO_POSITION_PROPERTY_NAME_STR
                                        || propname == GO_INNER_POSITION_PROPERTY_NAME_STR
                                        || propname == GO_OUTER_POSITION_PROPERTY_NAME_STR) {
                                        axesBoxPropertySet = propname;
                                        axesOuterPositionSet = axesOuterPositionSet
                                            || propname == GO_OUTER_POSITION_PROPERTY_NAME_STR;
                                    }
                                    if (flipsAutoMode || appliedAtSameValue) {
                                        // An equal enumerated value is not flagged by set().
                                        hp->setModified(true);
                                    }
                                    // a viewport placed by the user no longer follows the top
                                    if (flipsAutoMode
                                        && propname
                                            == GO_SCROLLABLE_VIEWPORT_LOCATION_PROPERTY_NAME_STR) {
                                        fp->findProperty(modePropertyName)
                                            ->set(ArrayOf::characterArray(
                                                GO_PROPERTY_VALUE_MANUAL_STR));
                                    }
                                    objectChanged = true;
                                    limitsAffected = limitsAffected
                                        || (limitsOwner && canMoveAutoLimits(propname));
                                    if (isPolarGridProperty(propname) && dynamic_cast<GOAxis*>(fp)
                                        && static_cast<GOAxis*>(fp)->isPolarAxes()) {
                                        polarGridRefreshNeeded = true;
                                        polarGridRestyleOnly = polarGridRestyleOnly
                                            && isPolarGridRestyleProperty(propname);
                                    }
                                    polarLimitsRefreshNeeded = polarLimitsRefreshNeeded
                                        || movesPolarAutoLimits(fp, propname);
                                    if (propname == GO_VISIBLE_PROPERTY_NAME_STR
                                        && dynamic_cast<GOAxis*>(fp)) {
                                        static_cast<GOAxis*>(fp)->syncPolarTitleVisibility();
                                    }
                                    if (fp->isType(GO_PROPERTY_VALUE_HEATMAP_STR)
                                        && isHeatmapChartProperty(propname)) {
                                        heatmapRefreshNeeded = true;
                                    }
                                    const std::string refreshFunction
                                        = chartRefreshFunctionName(fp, propname);
                                    if (!refreshFunction.empty()) {
                                        chartRefreshFunction = refreshFunction;
                                    }
                                }
                                if (objectChanged && dynamic_cast<GOAnnotation*>(fp)) {
                                    fp->updateState();
                                }
                            }
                        }
                    } catch (const NelsonException& e) {
                        for (auto it = savedPropertyValues.rbegin();
                            it != savedPropertyValues.rend(); ++it) {
                            try {
                                it->first->set(it->second);
                            } catch (...) {
                            }
                        }
                        savedPropertyValues.clear();
                        // The restored values are the state already applied: nothing is pending.
                        fp->clearAllChanged();
                        RaiseError(formatI18nMessage(Nelson::resolveMessageTemplate(
                                                         L"Nelson:graphics:gotErrorProperty",
                                                         L"Got error for property: %s"),
                                       propname)
                                + L"\n" + e.what(),
                            L"Nelson:graphics:propertyError");
                    }
                }
            }
            ptr += 2;
        }
        if (currentAxesSet && fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)) {
            // a current axes given by the user rises above the other axes, as axes(ax) does
            raiseCurrentAxes(fp);
        }
        if (objectChanged && userDataOnlyUpdate) {
            fp->clearAllChanged();
        } else if (objectChanged) {
            // a box the user gives an axes: its outside decorations move around it
            const bool axesBoxSet = !axesBoxPropertySet.empty() && dynamic_cast<GOAxis*>(fp);
            if (axesBoxSet) {
                rebaseAxesLayout(fp, axesBoxPropertySet);
                // an outer box given in the same call stays with the Position given with it
                if (!axesOuterPositionSet) {
                    static_cast<GOAxis*>(fp)->releaseUserOuterPosition();
                }
            }
            // An axes edit that moves no box only flags the axes: its ticks and layout are
            // computed once, at the next draw or read.
            std::vector<std::wstring> deferrableNames(namesSetInCall);
            if (childrenSet) {
                deferrableNames.push_back(GO_CHILDREN_PROPERTY_NAME_STR);
            }
            const bool deferAxesUpdate = !axesBoxSet && gridModesForcedAuto.empty()
                && isDeferredAxesUpdate(fp, deferrableNames);
            try {
                if (deferAxesUpdate) {
                    static_cast<GOAxis*>(fp)->markStateDirty();
                } else {
                    fp->updateState();
                }
                if (axesBoxSet) {
                    relayoutAxesDecorations(fp);
                }
            } catch (...) {
                for (auto it = savedPropertyValues.rbegin(); it != savedPropertyValues.rend();
                    ++it) {
                    try {
                        it->first->set(it->second);
                    } catch (...) {
                    }
                }
                // set() flags the restored property as modified. A successful
                // updateState() always ends by clearing the changed flags, so a
                // failed one must too: otherwise a leftover "changed" flag steers
                // the next updateState() down a stale branch (e.g. a dropdown then
                // rejects a valid Items change instead of resetting its selection).
                fp->clearAllChanged();
                throw;
            }
            savedPropertyValues.clear();
            // A grid <Name>Mode given as 'auto' after its value wins over the value.
            if (!gridModesForcedAuto.empty()) {
                for (const std::wstring& modeName : gridModesForcedAuto) {
                    fp->findProperty(modeName)->set(
                        ArrayOf::characterArray(GO_PROPERTY_VALUE_AUTO_STR));
                }
                fp->updateState();
            }
            if (limitsAffected && hasAutoLimits(limitsOwner)
                && isLimitsContributor(limitsOwner, fp)) {
                limitsOwner->markStateDirty();
            }
            // Rebuild the polar grid before the figure repaints, so the grid and
            // the plotted data share the new orientation and styling.
            // The polar .m code writing its own state rebuilds the grid itself.
            if (polarGridRefreshNeeded && !polarStateSync) {
                refreshPolarGrid(fp, false, polarGridRestyleOnly);
            }
            // the data of a polar plot moves the automatic radial limits
            if (polarLimitsRefreshNeeded) {
                refreshPolarGrid(fp->getParentAxis(), true);
            }
            // an edit of the ThetaAxis or RAxis ruler rebuilds its polar axes grid too
            if (GORuler* ruler = dynamic_cast<GORuler*>(fp)) {
                if (objectChanged
                    && (ruler->getAxisKind() == RULER_AXIS_THETA
                        || ruler->getAxisKind() == RULER_AXIS_R)) {
                    refreshPolarGrid(findGraphicsObject(ruler->getAxisHandle(), false));
                }
            }
            // Rebuild the heatmap's internal primitives so a changed property
            // (colour limits, labels, grid...) takes effect.
            if (heatmapRefreshNeeded) {
                refreshHeatmapChart(fp);
            }
            // A chart drawn by .m code (bubble cloud, word cloud, stem, polar
            // histogram or scatter) is drawn again so a changed property takes effect.
            if (!chartRefreshFunction.empty()) {
                refreshChartByFunction(fp, chartRefreshFunction);
            }
            updateParentTiledLayoutIfNeeded(fp);
            // a uicontrol is drawn with its figure too (Enable, String, Value...)
            if (!fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)
                && !fp->isType(GO_PROPERTY_VALUE_ROOT_STR)) {
                GOFigure* fig = fp->getParentFigure();
                if (fig) {
                    fig->setRenderingStateInvalid(true);
                    if (!fig->isDrawLater()) {
                        repaintOrDefer(fig, deferRepaint, figuresToRepaint);
                    }
                }
            } else if (fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)
                && (childrenSet || pointerSetInCall(namesSetInCall))) {
                // a new order of the children (stacking and tab order of the controls) or a
                // new pointer reaches the window
                GOFigure* fig = static_cast<GOFigure*>(fp);
                fig->setRenderingStateInvalid(true);
                if (!fig->isDrawLater()) {
                    repaintOrDefer(fig, deferRepaint, figuresToRepaint);
                }
            }
        } else if (autoLimitsRequested) {
            // Asking for 'auto' on a limit already automatic still recomputes it.
            GOAxis* axis = static_cast<GOAxis*>(fp);
            axis->markStateDirty();
            axis->updateStateIfDirty();
            GOFigure* fig = axis->getParentFigure();
            if (fig) {
                fig->setRenderingStateInvalid(true);
                if (!fig->isDrawLater()) {
                    repaintOrDefer(fig, deferRepaint, figuresToRepaint);
                }
            }
        }
        // linkprop and linkaxes: the linked properties set go to the other targets
        propagateGraphicsLinks(static_cast<int64>(gobjects[k]), namesSetInCall);
    }
    for (int64 figureHandle : figuresToRepaint) {
        GOFigure* fig = findGOFigure(figureHandle);
        if (fig && !fig->isDrawLater()) {
            fig->repaint();
        }
    }
    return ArrayOfVector();
}
//=============================================================================
// Properties whose change must rebuild the static .m polar grid handles.
static bool
isPolarGridProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_THETA_ZERO_LOCATION_PROPERTY_NAME_STR,
        GO_THETA_DIR_PROPERTY_NAME_STR, GO_R_COLOR_PROPERTY_NAME_STR,
        GO_THETA_COLOR_PROPERTY_NAME_STR, GO_R_GRID_PROPERTY_NAME_STR,
        GO_THETA_GRID_PROPERTY_NAME_STR, GO_R_MINOR_GRID_PROPERTY_NAME_STR,
        GO_THETA_MINOR_GRID_PROPERTY_NAME_STR, GO_R_DIR_PROPERTY_NAME_STR,
        GO_R_AXIS_LOCATION_PROPERTY_NAME_STR, GO_R_AXIS_LOCATION_MODE_PROPERTY_NAME_STR,
        GO_R_MINOR_TICK_PROPERTY_NAME_STR, GO_THETA_MINOR_TICK_PROPERTY_NAME_STR,
        GO_R_LIM_PROPERTY_NAME_STR, GO_R_LIM_MODE_PROPERTY_NAME_STR, GO_R_TICK_PROPERTY_NAME_STR,
        GO_R_TICK_MODE_PROPERTY_NAME_STR, GO_R_TICK_LABEL_PROPERTY_NAME_STR,
        GO_R_TICK_LABEL_MODE_PROPERTY_NAME_STR, GO_THETA_AXIS_UNITS_PROPERTY_NAME_STR,
        GO_THETA_LIM_PROPERTY_NAME_STR, GO_THETA_LIM_MODE_PROPERTY_NAME_STR,
        GO_THETA_TICK_PROPERTY_NAME_STR, GO_THETA_TICK_MODE_PROPERTY_NAME_STR,
        GO_THETA_TICK_LABEL_PROPERTY_NAME_STR, GO_THETA_TICK_LABEL_MODE_PROPERTY_NAME_STR,
        GO_TICK_LENGTH_PROPERTY_NAME_STR, GO_GRID_COLOR_PROPERTY_NAME_STR,
        GO_GRID_COLOR_MODE_PROPERTY_NAME_STR, GO_GRID_ALPHA_PROPERTY_NAME_STR,
        GO_GRID_LINE_STYLE_PROPERTY_NAME_STR, GO_MINOR_GRID_COLOR_PROPERTY_NAME_STR,
        GO_MINOR_GRID_COLOR_MODE_PROPERTY_NAME_STR, GO_MINOR_GRID_ALPHA_PROPERTY_NAME_STR,
        GO_MINOR_GRID_LINE_STYLE_PROPERTY_NAME_STR, GO_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_FONT_WEIGHT_PROPERTY_NAME_STR,
        GO_R_TICK_LABEL_ROTATION_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// Grid properties that only restyle the grid lines already drawn.
static bool
isPolarGridRestyleProperty(const std::wstring& propname)
{
    static const wstringVector names
        = { GO_GRID_COLOR_PROPERTY_NAME_STR, GO_GRID_COLOR_MODE_PROPERTY_NAME_STR,
              GO_GRID_ALPHA_PROPERTY_NAME_STR, GO_GRID_LINE_STYLE_PROPERTY_NAME_STR,
              GO_MINOR_GRID_COLOR_PROPERTY_NAME_STR, GO_MINOR_GRID_COLOR_MODE_PROPERTY_NAME_STR,
              GO_MINOR_GRID_ALPHA_PROPERTY_NAME_STR, GO_MINOR_GRID_LINE_STYLE_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// A set carrying the polar state struct in UserData comes from the polar .m code.
static bool
isPolarStateSync(const std::wstring& propname, const ArrayOf& value)
{
    return propname == GO_USER_DATA_PROPERTY_NAME_STR && value.isStruct() && value.isScalar()
        && value.isField("PolarAxes");
}
//=============================================================================
// Grid lines and labels of a polar axes are static .m handles built once by
// polarRefresh; a dot-set never touches them. Rebuild them through the private
// polarGridRefresh wrapper. The guard stops the rebuild, which sets axes
// properties itself, from re-entering this path.
static void
refreshPolarGrid(GraphicsObject* axisObject, bool onlyOnNewLimits, bool restyleOnly)
{
    static bool inProgress = false;
    if (inProgress || !axisObject) {
        return;
    }
    auto* eval = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    if (!eval) {
        return;
    }
    FunctionDefPtr funcDef;
    if (!lookupGraphicsPrivateFunction(eval, "polarGridRefresh", funcDef)) {
        return;
    }
    inProgress = true;
    try {
        ArrayOfVector inputs;
        inputs << ArrayOf::graphicsObject(
            findGraphicsObjectHandle(axisObject), axisObject->getClassName());
        if (onlyOnNewLimits || restyleOnly) {
            inputs << ArrayOf::logicalScalar(onlyOnNewLimits);
        }
        if (restyleOnly) {
            inputs << ArrayOf::logicalScalar(true);
        }
        funcDef->evaluateFunction(eval, inputs, 0);
    } catch (...) {
    }
    inProgress = false;
}
//=============================================================================
// Properties whose change must rebuild the heatmap's internal primitives.
static bool
isHeatmapChartProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_COLOR_LIMITS_PROPERTY_NAME_STR,
        GO_COLORBAR_VISIBLE_PROPERTY_NAME_STR, GO_GRID_VISIBLE_PROPERTY_NAME_STR,
        GO_CELL_LABEL_FORMAT_PROPERTY_NAME_STR, GO_CELL_LABEL_COLOR_PROPERTY_NAME_STR,
        GO_MISSING_DATA_LABEL_PROPERTY_NAME_STR, GO_COLOR_METHOD_PROPERTY_NAME_STR,
        GO_FONT_COLOR_PROPERTY_NAME_STR, GO_FONT_SIZE_PROPERTY_NAME_STR, GO_TITLE_PROPERTY_NAME_STR,
        GO_X_LABEL_PROPERTY_NAME_STR, GO_Y_LABEL_PROPERTY_NAME_STR,
        GO_COLOR_SCALING_PROPERTY_NAME_STR, GO_X_LIMITS_PROPERTY_NAME_STR,
        GO_Y_LIMITS_PROPERTY_NAME_STR, GO_X_DISPLAY_DATA_PROPERTY_NAME_STR,
        GO_Y_DISPLAY_DATA_PROPERTY_NAME_STR, GO_X_DISPLAY_LABELS_PROPERTY_NAME_STR,
        GO_Y_DISPLAY_LABELS_PROPERTY_NAME_STR, GO_COLOR_MAP_PROPERTY_NAME_STR,
        GO_MISSING_DATA_COLOR_PROPERTY_NAME_STR, GO_COLOR_DATA_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// A heatmap chart draws its image, grid and cell labels as internal .m handles
// built once; a dot-set never touches them. Rebuild them through the private
// heatmapRefresh wrapper. The guard stops re-entry from the rebuild.
static void
refreshHeatmapChart(GraphicsObject* chartObject)
{
    static bool inProgress = false;
    if (inProgress || !chartObject) {
        return;
    }
    auto* eval = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    if (!eval) {
        return;
    }
    FunctionDefPtr funcDef;
    if (!lookupGraphicsPrivateFunction(eval, "heatmapRefresh", funcDef)) {
        return;
    }
    inProgress = true;
    try {
        ArrayOfVector inputs;
        inputs << ArrayOf::graphicsObject(
            findGraphicsObjectHandle(chartObject), chartObject->getClassName());
        funcDef->evaluateFunction(eval, inputs, 0);
    } catch (...) {
    }
    inProgress = false;
}
//=============================================================================
// Properties whose change must re-lay out the word cloud.
static bool
isWordCloudChartProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_MAX_DISPLAY_WORDS_PROPERTY_NAME_STR,
        GO_COLOR_PROPERTY_NAME_STR, GO_HIGHLIGHT_COLOR_PROPERTY_NAME_STR,
        GO_SHAPE_PROPERTY_NAME_STR, GO_LAYOUT_NUM_PROPERTY_NAME_STR,
        GO_SIZE_POWER_PROPERTY_NAME_STR, GO_FONT_NAME_PROPERTY_NAME_STR, GO_BOX_PROPERTY_NAME_STR,
        GO_TITLE_PROPERTY_NAME_STR, GO_TITLE_FONT_NAME_PROPERTY_NAME_STR,
        GO_WORD_DATA_PROPERTY_NAME_STR, GO_SIZE_DATA_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// Properties whose change must lay out the scatter histogram chart again (its
// styles are synchronized in place by the chart itself).
static bool
isScatterHistogramLayoutProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_FONT_SIZE_PROPERTY_NAME_STR,
        GO_FONT_NAME_PROPERTY_NAME_STR, GO_SCATTER_PLOT_LOCATION_PROPERTY_NAME_STR,
        GO_SCATTER_PLOT_PROPORTION_PROPERTY_NAME_STR, GO_X_HISTOGRAM_DIRECTION_PROPERTY_NAME_STR,
        GO_Y_HISTOGRAM_DIRECTION_PROPERTY_NAME_STR, GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR,
        GO_POSITION_PROPERTY_NAME_STR, GO_INNER_POSITION_PROPERTY_NAME_STR,
        GO_OUTER_POSITION_PROPERTY_NAME_STR, GO_NUM_BINS_PROPERTY_NAME_STR,
        GO_HISTOGRAM_DISPLAY_STYLE_PROPERTY_NAME_STR, GO_TITLE_PROPERTY_NAME_STR,
        GO_X_LABEL_PROPERTY_NAME_STR, GO_Y_LABEL_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// Properties whose change must draw the parallel coordinates chart again.
static bool
isParallelPlotChartProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_DATA_PROPERTY_NAME_STR, GO_GROUP_DATA_PROPERTY_NAME_STR,
        GO_COLOR_PROPERTY_NAME_STR, GO_FONT_SIZE_PROPERTY_NAME_STR, GO_FONT_NAME_PROPERTY_NAME_STR,
        GO_COORDINATE_TICK_LABELS_PROPERTY_NAME_STR, GO_DATA_NORMALIZATION_PROPERTY_NAME_STR,
        GO_LINE_WIDTH_PROPERTY_NAME_STR, GO_LINE_STYLE_PROPERTY_NAME_STR,
        GO_LINE_ALPHA_PROPERTY_NAME_STR, GO_MARKER_STYLE_PROPERTY_NAME_STR,
        GO_MARKER_SIZE_PROPERTY_NAME_STR, GO_LEGEND_TITLE_PROPERTY_NAME_STR,
        GO_COORDINATE_LABEL_PROPERTY_NAME_STR, GO_DATA_LABEL_PROPERTY_NAME_STR,
        GO_LEGEND_VISIBLE_PROPERTY_NAME_STR, GO_TITLE_PROPERTY_NAME_STR,
        GO_JITTER_PROPERTY_NAME_STR, GO_GROUP_VARIABLE_PROPERTY_NAME_STR,
        GO_COORDINATE_DATA_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// Properties whose change must draw the bubble cloud again.
static bool
isBubbleCloudChartProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_FONT_COLOR_PROPERTY_NAME_STR,
        GO_FONT_NAME_PROPERTY_NAME_STR, GO_FONT_SIZE_PROPERTY_NAME_STR,
        GO_COLOR_ORDER_PROPERTY_NAME_STR, GO_FACE_ALPHA_PROPERTY_NAME_STR,
        GO_FACE_COLOR_PROPERTY_NAME_STR, GO_EDGE_COLOR_PROPERTY_NAME_STR,
        GO_LEGEND_VISIBLE_PROPERTY_NAME_STR, GO_MAX_DISPLAY_BUBBLES_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// Properties whose change must draw a stem again.
static bool
isStemChartProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_COLOR_PROPERTY_NAME_STR,
        GO_LINE_STYLE_PROPERTY_NAME_STR, GO_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_MARKER_PROPERTY_NAME_STR, GO_MARKER_SIZE_PROPERTY_NAME_STR,
        GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR, GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR,
        GO_BASE_VALUE_PROPERTY_NAME_STR, GO_X_DATA_PROPERTY_NAME_STR, GO_Y_DATA_PROPERTY_NAME_STR,
        GO_BRUSH_DATA_PROPERTY_NAME_STR, GO_BRUSH_COLOR_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// Properties whose change must draw a polar histogram again.
static bool
isPolarHistogramChartProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_BIN_WIDTH_PROPERTY_NAME_STR,
        GO_BIN_EDGES_PROPERTY_NAME_STR, GO_NUM_BINS_PROPERTY_NAME_STR, GO_DATA_PROPERTY_NAME_STR,
        GO_DISPLAY_STYLE_PROPERTY_NAME_STR, GO_EDGE_ALPHA_PROPERTY_NAME_STR,
        GO_EDGE_COLOR_PROPERTY_NAME_STR, GO_FACE_ALPHA_PROPERTY_NAME_STR,
        GO_FACE_COLOR_PROPERTY_NAME_STR, GO_LINE_STYLE_PROPERTY_NAME_STR,
        GO_LINE_WIDTH_PROPERTY_NAME_STR, GO_NORMALIZATION_PROPERTY_NAME_STR,
        GO_VISIBLE_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// Properties whose change must draw a polar scatter again.
static bool
isPolarScatterChartProperty(const std::wstring& propname)
{
    static const wstringVector names = { GO_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_MARKER_PROPERTY_NAME_STR, GO_MARKER_EDGE_COLOR_PROPERTY_NAME_STR,
        GO_MARKER_FACE_COLOR_PROPERTY_NAME_STR, GO_MARKER_EDGE_ALPHA_PROPERTY_NAME_STR,
        GO_MARKER_FACE_ALPHA_PROPERTY_NAME_STR, GO_SIZE_DATA_PROPERTY_NAME_STR,
        GO_C_DATA_PROPERTY_NAME_STR, GO_THETA_DATA_PROPERTY_NAME_STR, GO_R_DATA_PROPERTY_NAME_STR,
        GO_R_JITTER_PROPERTY_NAME_STR, GO_R_JITTER_WIDTH_PROPERTY_NAME_STR,
        GO_THETA_JITTER_PROPERTY_NAME_STR, GO_THETA_JITTER_WIDTH_PROPERTY_NAME_STR,
        GO_X_JITTER_PROPERTY_NAME_STR, GO_X_JITTER_WIDTH_PROPERTY_NAME_STR,
        GO_Y_JITTER_PROPERTY_NAME_STR, GO_Y_JITTER_WIDTH_PROPERTY_NAME_STR,
        GO_VISIBLE_PROPERTY_NAME_STR };
    return std::find(names.begin(), names.end(), propname) != names.end();
}
//=============================================================================
// The private .m function that draws the chart again after propname changed, or "".
static std::string
chartRefreshFunctionName(GraphicsObject* fp, const std::wstring& propname)
{
    if (fp->isType(GO_PROPERTY_VALUE_BUBBLE_CLOUD_STR) && isBubbleCloudChartProperty(propname)) {
        return "bubblecloudRefresh";
    }
    if (fp->isType(GO_PROPERTY_VALUE_WORD_CLOUD_STR) && isWordCloudChartProperty(propname)) {
        return "wordcloudRefresh";
    }
    if (fp->isType(GO_PROPERTY_VALUE_STEM_STR) && isStemChartProperty(propname)) {
        return "stemRefresh";
    }
    if (fp->isType(GO_PROPERTY_VALUE_AREA_STR)
        && (propname == GO_BASE_VALUE_PROPERTY_NAME_STR || propname == GO_X_DATA_PROPERTY_NAME_STR
            || propname == GO_Y_DATA_PROPERTY_NAME_STR)) {
        return "areaRefresh";
    }
    if (fp->isType(GO_PROPERTY_VALUE_PARALLEL_PLOT_STR) && isParallelPlotChartProperty(propname)) {
        return "parallelplotRefresh";
    }
    if (fp->isType(GO_PROPERTY_VALUE_STACKED_LINE_CHART_STR)
        && (propname == GO_LEGEND_VISIBLE_PROPERTY_NAME_STR
            || propname == GO_AXES_PROPERTIES_PROPERTY_NAME_STR)) {
        return "stackedplotRefresh";
    }
    if (fp->isType(GO_PROPERTY_VALUE_SCATTER_HISTOGRAM_STR)
        && isScatterHistogramLayoutProperty(propname)) {
        return "scatterhistogramRefresh";
    }
    GOAxis* axis = fp->getParentAxis();
    if (!axis || !axis->isPolarAxes()) {
        return {};
    }
    if (fp->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR) && isPolarHistogramChartProperty(propname)) {
        return "polarhistogramRefresh";
    }
    if (fp->isType(GO_PROPERTY_VALUE_SCATTER_STR) && isPolarScatterChartProperty(propname)) {
        return "polarscatterRefresh";
    }
    return {};
}
//=============================================================================
// A chart drawn by .m code is drawn again by its private refresh function, called with the
// chart. The guard stops re-entry from the refresh.
static void
refreshChartByFunction(GraphicsObject* chartObject, const std::string& functionName)
{
    refreshChartByPrivateFunction(chartObject, functionName, {});
}
//=============================================================================
void
refreshChartByPrivateFunction(
    GraphicsObject* chartObject, const std::string& functionName, const ArrayOfVector& extraInputs)
{
    if (chartRefreshInProgress || !chartObject) {
        return;
    }
    auto* eval = static_cast<Evaluator*>(NelsonConfiguration::getInstance()->getMainEvaluator());
    if (!eval) {
        return;
    }
    FunctionDefPtr funcDef;
    if (!lookupGraphicsPrivateFunction(eval, functionName, funcDef)) {
        return;
    }
    chartRefreshInProgress = true;
    try {
        ArrayOfVector inputs;
        inputs << ArrayOf::graphicsObject(
            findGraphicsObjectHandle(chartObject), chartObject->getClassName());
        for (const ArrayOf& input : extraInputs) {
            inputs << input;
        }
        funcDef->evaluateFunction(eval, inputs, 0);
    } catch (...) {
    }
    chartRefreshInProgress = false;
}
//=============================================================================
static bool
isLimitModeRequest(GraphicsObject* fp, const std::wstring& propname, const ArrayOf& value,
    const std::wstring& mode)
{
    if (!fp->isType(GO_PROPERTY_VALUE_AXES_STR) || !value.isRowVectorCharacterArray()) {
        return false;
    }
    return (propname == GO_X_LIM_MODE_PROPERTY_NAME_STR
               || propname == GO_Y_LIM_MODE_PROPERTY_NAME_STR
               || propname == GO_Z_LIM_MODE_PROPERTY_NAME_STR
               || propname == GO_C_LIM_MODE_PROPERTY_NAME_STR
               || propname == GO_A_LIM_MODE_PROPERTY_NAME_STR)
        && StringHelpers::iequals(value.asWideString(), mode);
}
//=============================================================================
// Purely cosmetic properties never move the automatic limits, everything else might.
static bool
canMoveAutoLimits(const std::wstring& propname)
{
    static const wstringVector cosmetic = { GO_COLOR_PROPERTY_NAME_STR,
        GO_LINE_WIDTH_PROPERTY_NAME_STR, GO_LINE_STYLE_PROPERTY_NAME_STR,
        GO_FACE_COLOR_PROPERTY_NAME_STR, GO_EDGE_COLOR_PROPERTY_NAME_STR,
        GO_DISPLAY_NAME_PROPERTY_NAME_STR, GO_TAG_PROPERTY_NAME_STR, GO_USER_DATA_PROPERTY_NAME_STR,
        GO_SELECTED_PROPERTY_NAME_STR };
    return std::find(cosmetic.begin(), cosmetic.end(), propname) == cosmetic.end();
}
//=============================================================================
static bool
hasAutoLimits(GOAxis* axis)
{
    return axis->isAuto(GO_X_LIM_MODE_PROPERTY_NAME_STR)
        || axis->isAuto(GO_Y_LIM_MODE_PROPERTY_NAME_STR)
        || axis->isAuto(GO_Z_LIM_MODE_PROPERTY_NAME_STR)
        || axis->isAuto(GO_C_LIM_MODE_PROPERTY_NAME_STR)
        || axis->isAuto(GO_A_LIM_MODE_PROPERTY_NAME_STR);
}
//=============================================================================
// Titles and labels have the axes as Parent but are not among its Children.
static bool
isLimitsContributor(GOAxis* axis, GraphicsObject* object)
{
    auto* parent = dynamic_cast<GOGObjectsProperty*>(
        object->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    auto* children = dynamic_cast<GOGObjectsProperty*>(
        axis->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!parent || !children || parent->data().empty()) {
        return false;
    }
    if (parent->data()[0] != findGraphicsObjectHandle(axis)) {
        return true;
    }
    std::vector<int64> handles(children->data());
    return std::find(handles.begin(), handles.end(), findGraphicsObjectHandle(object))
        != handles.end();
}
//=============================================================================
static GraphicsObject*
resolveGraphicsObject(nelson_handle handle)
{
    GraphicsObject* fp = nullptr;
    if (handle == HANDLE_ROOT_OBJECT) {
        fp = getGraphicsRootObject();
    } else if (handle >= HANDLE_OFFSET_OBJECT) {
        fp = findGraphicsObject(handle);
    } else {
        fp = static_cast<GraphicsObject*>(findGOFigure(handle));
    }
    if (!fp) {
        Error(L"Nelson:graphics:invalidHandle", L"Invalid handle.");
    }
    return fp;
}
//=============================================================================
// Values kept for older code but not offered by set(h): 'oblique', 'light'/'demi',
// 'phong', and Units 'data' outside text, where it is refused anyway.
static bool
isUnlistedLegacyChoice(GraphicsObject* fp, const std::wstring& propname, const std::wstring& choice)
{
    if (propname == GO_FONT_ANGLE_PROPERTY_NAME_STR) {
        return choice == GO_PROPERTY_VALUE_OBLIQUE_STR;
    }
    if (propname == GO_FONT_WEIGHT_PROPERTY_NAME_STR) {
        return choice == GO_PROPERTY_VALUE_LIGHT_STR || choice == GO_PROPERTY_VALUE_DEMI_STR;
    }
    if (propname == GO_EDGE_LIGHTING_PROPERTY_NAME_STR
        || propname == GO_FACE_LIGHTING_PROPERTY_NAME_STR) {
        return choice == GO_PROPERTY_VALUE_PHONG_STR;
    }
    if (propname == GO_UNITS_PROPERTY_NAME_STR) {
        return choice == GO_PROPERTY_VALUE_DATA_STR && !fp->isType(GO_PROPERTY_VALUE_TEXT_STR);
    }
    return false;
}
//=============================================================================
static ArrayOf
choicesCellFromProperty(GraphicsObject* fp, const std::wstring& propname)
{
    std::vector<std::wstring> choices;
    GOGenericProperty* hp = fp->findProperty(propname, false);
    if (hp) {
        choices = hp->getDictionary();
    }
    choices.erase(std::remove_if(choices.begin(), choices.end(),
                      [&](const std::wstring& choice) {
                          return isUnlistedLegacyChoice(fp, propname, choice);
                      }),
        choices.end());
    size_t nbChoices = choices.size();
    ArrayOf* elements = static_cast<ArrayOf*>(ArrayOf::allocateArrayOf(NLS_CELL_ARRAY, nbChoices));
    Dimensions dims(nbChoices, nbChoices == 0 ? 0 : 1);
    ArrayOf cell(NLS_CELL_ARRAY, dims, elements);
    for (size_t k = 0; k < nbChoices; ++k) {
        elements[k] = ArrayOf::characterArray(choices[k]);
    }
    return cell;
}
//=============================================================================
static ArrayOfVector
graphics_object_set_introspection(const ArrayOfVector& argIn)
{
    if (!argIn[0].isScalar()) {
        Error(L"Nelson:graphics:expectedScalarGraphicsObject", L"Scalar graphics object expected.");
    }
    const nelson_handle* gobjects = static_cast<const nelson_handle*>(argIn[0].dataPointer());
    GraphicsObject* fp = resolveGraphicsObject(gobjects[0]);
    ArrayOfVector retval;
    if (argIn.size() == 2) {
        std::wstring propname = canonicalObjectPropertyName(fp, argIn[1].asWideString());
        if (!fp->findProperty(propname, false)) {
            Error(L"Nelson:graphics:unrecognizedProperty", L"Unrecognized property: %s", propname);
        }
        retval << choicesCellFromProperty(fp, propname);
        return retval;
    }
    wstringVector fieldnames = fp->getVisibleFieldnames();
    wstringVector settableNames;
    ArrayOfVector values;
    settableNames.reserve(fieldnames.size());
    values.reserve(fieldnames.size());
    for (const auto& name : fieldnames) {
        if (!fp->isWritable(name)) {
            continue;
        }
        settableNames.push_back(name);
        values << choicesCellFromProperty(fp, name);
    }
    retval << ArrayOf::structScalar(settableNames, values);
    return retval;
}
//=============================================================================
static bool
isGridModeSetAfterValue(const std::wstring& propname, const ArrayOf& value,
    const std::vector<std::wstring>& namesSetInCall)
{
    static const std::vector<std::wstring> gridModes = { GO_GRID_ALPHA_MODE_PROPERTY_NAME_STR,
        GO_GRID_COLOR_MODE_PROPERTY_NAME_STR, GO_GRID_LINE_WIDTH_MODE_PROPERTY_NAME_STR,
        GO_MINOR_GRID_ALPHA_MODE_PROPERTY_NAME_STR, GO_MINOR_GRID_COLOR_MODE_PROPERTY_NAME_STR,
        GO_MINOR_GRID_LINE_WIDTH_MODE_PROPERTY_NAME_STR, GO_COLOR_MODE_PROPERTY_NAME_STR,
        GO_LINE_STYLE_MODE_PROPERTY_NAME_STR };
    if (std::find(gridModes.begin(), gridModes.end(), propname) == gridModes.end()) {
        return false;
    }
    if (!value.isRowVectorCharacterArray() && !value.isScalarStringArray()) {
        return false;
    }
    if (!StringHelpers::iequals(value.asWideString(), GO_PROPERTY_VALUE_AUTO_STR)) {
        return false;
    }
    const std::wstring baseName = propname.substr(0, propname.size() - 4);
    return std::find(namesSetInCall.begin(), namesSetInCall.end(), baseName)
        != namesSetInCall.end();
}
//=============================================================================
static bool
propertyValueAlreadySet(GOGenericProperty* hp, const ArrayOf& value)
{
    return stringPropertyAlreadySet(hp, value) || vectorPropertyAlreadySet(hp, value)
        || logicalPropertyAlreadySet(hp, value) || gobjectsPropertyAlreadySet(hp, value);
}
//=============================================================================
static bool
stringPropertyAlreadySet(GOGenericProperty* hp, const ArrayOf& value)
{
    GOStringProperty* property = dynamic_cast<GOStringProperty*>(hp);
    if (!property || (!value.isRowVectorCharacterArray() && !value.isScalarStringArray())) {
        return false;
    }
    // a table variable keeps a value as given (index, logical, cell, string): its text is
    // then empty, and only a value read back as that text is already set
    if (!property->get().isRowVectorCharacterArray()) {
        return false;
    }
    return property->data() == value.asWideString();
}
//=============================================================================
static bool
vectorPropertyAlreadySet(GOGenericProperty* hp, const ArrayOf& value)
{
    GOVectorProperty* property = dynamic_cast<GOVectorProperty*>(hp);
    if (!property || (!value.isNumeric() && !value.isLogical()) || value.isComplex()) {
        return false;
    }
    // the stored values are read in place, and their count is checked before any conversion
    const std::vector<double>& current = property->values();
    if (current.size() != static_cast<size_t>(value.elementCount())) {
        return false;
    }
    ArrayOf asDouble(value);
    asDouble.promoteType(NLS_DOUBLE);
    const double* values = static_cast<const double*>(asDouble.dataPointer());
    for (indexType k = 0; k < asDouble.elementCount(); ++k) {
        if (!std::isfinite(values[k]) || current[k] != values[k]) {
            return false;
        }
    }
    return true;
}
//=============================================================================
static bool
logicalPropertyAlreadySet(GOGenericProperty* hp, const ArrayOf& value)
{
    GOScalarLogicalProperty* property = dynamic_cast<GOScalarLogicalProperty*>(hp);
    if (!property || !value.isScalar() || (!value.isLogical() && !value.isNumeric())) {
        return false;
    }
    return property->data() == (value.asDoubleScalar() != 0);
}
//=============================================================================
static bool
gobjectsPropertyAlreadySet(GOGenericProperty* hp, const ArrayOf& value)
{
    GOGObjectsProperty* property = dynamic_cast<GOGObjectsProperty*>(hp);
    if (!property) {
        return false;
    }
    std::vector<int64> current = property->data();
    if (value.isEmpty()) {
        return current.empty();
    }
    if (!value.isGraphicsObject() || current.size() != static_cast<size_t>(value.elementCount())) {
        return false;
    }
    const int64* handles = static_cast<const int64*>(value.dataPointer());
    for (indexType k = 0; k < value.elementCount(); ++k) {
        if (current[k] != handles[k]) {
            return false;
        }
    }
    return true;
}
//=============================================================================
static void
checkVisiblePropertyAppliesToObject(GraphicsObject* fp, const std::wstring& propname)
{
    if (!fp->isType(GO_PROPERTY_VALUE_SUBPLOT_TEXT_STR)) {
        return;
    }
    if (isTiledLayoutSubplotTextFontSizeMode(fp, propname)) {
        return;
    }
    wstringVector fieldnames = fp->getVisibleFieldnames();
    if (std::find(fieldnames.begin(), fieldnames.end(), propname) == fieldnames.end()) {
        Error(L"Nelson:graphics:unrecognizedProperty", L"Unrecognized property: %s", propname);
    }
}
//=============================================================================
static std::wstring
themeNameFromValue(const ArrayOf& value)
{
    if (value.isClassType() && value.classType() == GO_CLASS_NAME_GRAPHICS_THEME_STR) {
        return value.field("BaseColorStyle").asWideString();
    }
    return value.asWideString();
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
setContextMenuProperty(GraphicsObject* fp, ArrayOf value)
{
    GOGObjectsProperty* property
        = static_cast<GOGObjectsProperty*>(fp->findProperty(GO_CONTEXT_MENU_PROPERTY_NAME_STR));
    if (value.isEmpty()) {
        property->set(value);
        return;
    }
    if (!value.isGraphicsObject() || value.elementCount() != 1) {
        Error(L"Nelson:uimenu:expectedContextMenu", L"Context menu graphics object expected.");
    }
    go_handle handle = value.asGraphicsObjectScalar();
    GraphicsObject* contextMenu = graphicsObjectFromHandle(handle, true);
    if (!contextMenu->isType(GO_PROPERTY_VALUE_UICONTEXTMENU_STR)) {
        Error(L"Nelson:uimenu:expectedContextMenu", L"Context menu graphics object expected.");
    }
    property->set(value);
}
//=============================================================================
static bool
isReplaceableTextReferenceProperty(const std::wstring& propname)
{
    return propname == GO_TITLE_PROPERTY_NAME_STR || propname == GO_SUBTITLE_PROPERTY_NAME_STR
        || propname == GO_X_LABEL_PROPERTY_NAME_STR || propname == GO_Y_LABEL_PROPERTY_NAME_STR
        || propname == GO_Z_LABEL_PROPERTY_NAME_STR || propname == GO_LABEL_PROPERTY_NAME_STR;
}
//=============================================================================
static bool
setObjectReferenceProperty(GraphicsObject* fp, const std::wstring& propname, ArrayOf value)
{
    GOGObjectsProperty* hp = static_cast<GOGObjectsProperty*>(fp->findProperty(propname));
    std::vector<int64> oldHandles(hp->data());
    // Re-assigning the same text object does not flag it, so its fonts are not resynced.
    const bool changed = !sameObjectReferences(oldHandles, value);
    if (changed) {
        hp->set(value);
    }
    std::vector<int64> newHandles(hp->data());
    std::vector<int64> childHandles;
    GOGObjectsProperty* children
        = dynamic_cast<GOGObjectsProperty*>(fp->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children) {
        childHandles = children->data();
    }
    for (int64 handle : newHandles) {
        if (handle < HANDLE_OFFSET_OBJECT) {
            continue;
        }
        if (std::find(oldHandles.begin(), oldHandles.end(), handle) != oldHandles.end()) {
            if (isReplaceableTextReferenceProperty(propname)
                && std::find(childHandles.begin(), childHandles.end(), handle)
                    != childHandles.end()) {
                GraphicsObject* object = findGraphicsObject(handle, false);
                if (object && object->referenceCount() <= 1) {
                    object->reference();
                }
            }
            continue;
        }
        GraphicsObject* object = findGraphicsObject(handle, false);
        if (object) {
            object->reference();
        }
    }
    for (int64 handle : oldHandles) {
        if (handle < HANDLE_OFFSET_OBJECT) {
            continue;
        }
        if (std::find(newHandles.begin(), newHandles.end(), handle) != newHandles.end()) {
            continue;
        }
        GraphicsObject* object = findGraphicsObject(handle, false);
        if (object) {
            object->dereference();
            if (object->referenceCount() <= 0) {
                deleteGraphicsObject(handle, false, false);
            }
        }
    }
    return changed;
}
//=============================================================================
static void
deleteReplacedTextObjects(
    const std::vector<int64>& oldHandles, const std::vector<int64>& newHandles)
{
    for (int64 handle : oldHandles) {
        if (handle < HANDLE_OFFSET_OBJECT) {
            continue;
        }
        if (std::find(newHandles.begin(), newHandles.end(), handle) != newHandles.end()) {
            continue;
        }
        GraphicsObject* oldObject = findGraphicsObject(handle, false);
        if (oldObject && oldObject->isType(GO_PROPERTY_VALUE_TEXT_STR)) {
            deleteGraphicsObject(handle, false, false);
        }
    }
}
//=============================================================================
static std::wstring
lowerCopy(const std::wstring& value)
{
    std::wstring result(value);
    StringHelpers::to_lower(result);
    return result;
}
//=============================================================================
static std::wstring
canonicalObjectPropertyName(GraphicsObject* fp, const std::wstring& requested)
{
    if (!fp) {
        return requested;
    }
    if (fp->findProperty(requested, false)) {
        // a hidden alias of the reference is set as the property it stands for
        return referenceHiddenAliasTarget(fp->getType(), requested);
    }
    std::wstring lowered = lowerCopy(requested);
    for (const auto& fieldName : fp->fieldnames()) {
        if (lowerCopy(fieldName) == lowered) {
            return fieldName;
        }
    }
    // Fall back to the shortest unambiguous leading-substring match
    // (e.g. set(h,'FaceC','r'), set(gca,'pos',[...])).
    return fp->resolvePartialPropertyName(requested);
}
//=============================================================================
static std::wstring
canonicalLayoutPropertyName(GOTiledChartLayout* layout, const std::wstring& requested)
{
    if (layout->haveProperty(requested)) {
        return requested;
    }
    std::wstring lowered = lowerCopy(requested);
    for (const auto& fieldName : layout->fieldnames()) {
        if (lowerCopy(fieldName) == lowered) {
            return fieldName;
        }
    }
    return requested;
}
//=============================================================================
static std::pair<int, int>
gridSizeFromArray(const ArrayOf& value)
{
    if (!value.isNumeric() || value.isComplex() || value.elementCount() != 2) {
        Error(L"Nelson:tiledlayout:invalidGridSize",
            L"%s must be a two-element positive integer vector.", std::wstring(L"GridSize"));
    }
    std::vector<double> values = value.asDoubleVector();
    int rows = (int)values[0];
    int cols = (int)values[1];
    if (rows < 1 || cols < 1 || values[0] != std::floor(values[0])
        || values[1] != std::floor(values[1])) {
        Error(L"Nelson:tiledlayout:invalidGridSize",
            L"%s must be a two-element positive integer vector.", std::wstring(L"GridSize"));
    }
    return { rows, cols };
}
//=============================================================================
static ArrayOf
normalizeLayoutValue(const std::wstring& propname, ArrayOf value)
{
    if (!value.isRowVectorCharacterArray() && !value.isScalarStringArray()) {
        return value;
    }

    std::wstring lowered = lowerCopy(value.asWideString());
    if (propname == GO_TILE_SPACING_PROPERTY_NAME_STR) {
        if (lowered == L"normal") {
            lowered = GO_PROPERTY_VALUE_LOOSE_STR;
        }
        return ArrayOf::characterArray(lowered);
    }
    if (propname == GO_PADDING_PROPERTY_NAME_STR) {
        if (lowered == L"normal") {
            lowered = GO_PROPERTY_VALUE_LOOSE_STR;
        } else if (lowered == L"none") {
            lowered = GO_PROPERTY_VALUE_TIGHT_STR;
        }
        return ArrayOf::characterArray(lowered);
    }
    if (propname == GO_TILE_INDEXING_PROPERTY_NAME_STR
        || propname == GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR
        || propname == GO_UNITS_PROPERTY_NAME_STR
        || propname == GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR
        || propname == GO_VISIBLE_PROPERTY_NAME_STR) {
        return ArrayOf::characterArray(lowered);
    }
    return value;
}
//=============================================================================
static bool
setTiledLayoutProperty(GraphicsObject* fp, const std::wstring& propname, ArrayOf value)
{
    GOTiledChartLayout* layout = dynamic_cast<GOTiledChartLayout*>(fp);
    if (!layout) {
        return false;
    }
    std::wstring canonical = canonicalLayoutPropertyName(layout, propname);
    if (!layout->haveProperty(canonical)) {
        Error(L"Nelson:graphics:unknownProperty", L"Unknown property: %s", propname);
    }
    if (canonical == GO_TILE_ARRANGEMENT_PROPERTY_NAME_STR) {
        Error(L"Nelson:graphics:readOnlyProperty", L"Property is read-only: %s", canonical);
    }
    if (canonical == GO_GRID_SIZE_PROPERTY_NAME_STR) {
        auto [rows, cols] = gridSizeFromArray(value);
        layout->setGridSizeFromUser(rows, cols);
        return true;
    }
    if (!layout->isWritable(canonical)) {
        Error(L"Nelson:graphics:readOnlyProperty", L"Property is read-only: %s", canonical);
    }
    if (isReplaceableTextReferenceProperty(canonical)
        && dynamic_cast<GOGObjectsProperty*>(layout->findProperty(canonical))) {
        setObjectReferenceProperty(layout, canonical, value);
    } else {
        layout->findProperty(canonical)->set(normalizeLayoutValue(canonical, value));
    }
    return true;
}
//=============================================================================
static void
updateParentTiledLayoutIfNeeded(GraphicsObject* fp)
{
    if (!fp || fp->getType() == GO_PROPERTY_VALUE_TILED_LAYOUT_STR) {
        return;
    }
    GOGObjectsProperty* parent
        = dynamic_cast<GOGObjectsProperty*>(fp->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    if (!parent || parent->data().empty()) {
        return;
    }
    int64 parentHandle = parent->data()[0];
    if (parentHandle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(parentHandle)) {
        return;
    }
    GraphicsObject* parentObject = findGraphicsObject(parentHandle, false);
    GOColorBar* parentColorBar = dynamic_cast<GOColorBar*>(parentObject);
    if (parentColorBar && fp->getType() == L"layoutoptions") {
        parentColorBar->updateState();
        return;
    }
    GOLegend* parentLegend = dynamic_cast<GOLegend*>(parentObject);
    if (parentLegend
        && (fp->getType() == L"layoutoptions" || fp->getType() == GO_PROPERTY_VALUE_TEXT_STR)) {
        parentLegend->updateState();
        return;
    }
    if (!parentObject || parentObject->getType() != GO_PROPERTY_VALUE_TILED_LAYOUT_STR) {
        return;
    }
    parentObject->updateState();
}
//=============================================================================
static void
setParent(GraphicsObject* fp, ArrayOf newParent)
{

    go_handle goNewParent = newParent.asGraphicsObjectScalar();
    if (fp->isType(GO_PROPERTY_VALUE_FIGURE_STR)) {
        // A figure always belongs to the root: setting the root again is accepted.
        if (goNewParent != HANDLE_ROOT_OBJECT) {
            Error(L"Nelson:graphics:figureParentRoot", L"The parent of a figure must be the root.");
        }
        return;
    }
    if (isHostedChart(fp)) {
        setHeatmapParent(fp, goNewParent, newParent);
        return;
    }
    validateGO(goNewParent);
    go_handle childHandle = findGraphicsObjectHandle(fp);
    if (childHandle == HANDLE_UNASSIGNED_OBJECT) {
        Error(L"Nelson:graphics:invalidHandle", L"Invalid handle.");
    }
    if (fp->isType(GO_PROPERTY_VALUE_UICONTEXTMENU_STR)
        || fp->isType(GO_PROPERTY_VALUE_UIMENU_STR)) {
        setGraphicsMenuParent(childHandle, goNewParent);
        return;
    }

    GOGObjectsProperty* hParent
        = dynamic_cast<GOGObjectsProperty*>(fp->findProperty(GO_PARENT_PROPERTY_NAME_STR, false));
    if (!hParent) {
        return;
    }
    checkUIParentChange(fp, newParent);
    std::vector<int64> oldParents(hParent->data());
    hParent->set(newParent);
    if (oldParents.size() == 1 && oldParents[0] != goNewParent) {
        removeChildReference(oldParents[0], childHandle);
    }
    addChildReference(goNewParent, childHandle);
}
//=============================================================================
// A Children list read from a container names a chart for its host axes and colorbar:
// the stored list gets them back.
static ArrayOf
chartsAsStoredChildren(GraphicsObject* fp, const ArrayOf& children)
{
    if (children.dataClass() != NLS_GO_HANDLE || children.isEmpty()) {
        return children;
    }
    const int64* handles = static_cast<const int64*>(children.dataPointer());
    const indexType count = children.elementCount();
    std::vector<int64> stored;
    bool changed = false;
    for (indexType k = 0; k < count; ++k) {
        GraphicsObject* object
            = handles[k] >= HANDLE_OFFSET_OBJECT && !isDeletedGraphicsObject(handles[k])
            ? findGraphicsObject(handles[k], false)
            : nullptr;
        std::vector<int64> owned = chartOwnedHandles(object);
        if (owned.empty() || object->getParentAxis() == fp) {
            stored.push_back(handles[k]);
        } else {
            stored.insert(stored.end(), owned.begin(), owned.end());
            changed = true;
        }
    }
    if (!changed) {
        return children;
    }
    auto* dp = (nelson_handle*)ArrayOf::allocateArrayOf(NLS_GO_HANDLE, stored.size());
    ArrayOf ret = ArrayOf(NLS_GO_HANDLE, Dimensions(stored.size(), 1), dp);
    for (size_t k = 0; k < stored.size(); ++k) {
        dp[k] = stored[k];
    }
    return ret;
}
//=============================================================================
// The heatmap a property value names, nullptr for anything else.
static GraphicsObject*
chartFromValue(const ArrayOf& value)
{
    if (!value.isGraphicsObject()) {
        return nullptr;
    }
    ArrayOfVector arguments;
    arguments << value;
    return targetedChart(arguments);
}
//=============================================================================
// True for the properties of a heatmap that its host axes holds.
static bool
isChartHostProperty(GraphicsObject* fp, const std::wstring& propname)
{
    if (!fp->isType(GO_PROPERTY_VALUE_HEATMAP_STR) || !fp->getParentAxis()) {
        return false;
    }
    return propname == GO_POSITION_PROPERTY_NAME_STR
        || propname == GO_INNER_POSITION_PROPERTY_NAME_STR
        || propname == GO_OUTER_POSITION_PROPERTY_NAME_STR || propname == GO_UNITS_PROPERTY_NAME_STR
        || propname == GO_POSITION_CONSTRAINT_PROPERTY_NAME_STR;
}
//=============================================================================
// A hosted chart moves with its host axes, and only to a figure, a ui container or a
// layout; the legend of a parallelplot goes with them.
static void
setHeatmapParent(GraphicsObject* fp, go_handle goNewParent, ArrayOf newParent)
{
    GraphicsObject* container = nullptr;
    if (goNewParent != HANDLE_ROOT_OBJECT) {
        try {
            container = graphicsObjectFromHandle(goNewParent, false);
        } catch (const NelsonException&) {
            container = nullptr;
        }
    }
    const bool validContainer = container
        && (container->isType(GO_PROPERTY_VALUE_FIGURE_STR)
            || container->isType(GO_PROPERTY_VALUE_UIPANEL_STR)
            || container->isType(GO_PROPERTY_VALUE_UITAB_STR)
            || container->isType(GO_PROPERTY_VALUE_UIBUTTONGROUP_STR)
            || container->isType(GO_PROPERTY_VALUE_UIGRIDLAYOUT_STR)
            || container->isType(GO_PROPERTY_VALUE_TILED_LAYOUT_STR));
    if (!validContainer) {
        Error(L"Nelson:heatmap:invalidParent",
            L"Parent must be a figure, a ui container or a tiled layout.");
    }
    std::vector<int64> owned = chartOwnedHandles(fp);
    for (int64 handle : owned) {
        GraphicsObject* object = findGraphicsObject(handle, false);
        if (object && !object->isType(GO_PROPERTY_VALUE_COLORBAR_STR)) {
            setParent(object, newParent);
        }
    }
}
//=============================================================================
static void
addChildReference(go_handle parentHandle, go_handle childHandle)
{
    if (parentHandle == HANDLE_ROOT_OBJECT) {
        return;
    }
    GraphicsObject* parent = graphicsObjectFromHandle(parentHandle, false);
    if (!parent) {
        return;
    }
    GOGObjectsProperty* children = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return;
    }
    std::vector<int64> childHandles(children->data());
    if (std::find(childHandles.begin(), childHandles.end(), childHandle) == childHandles.end()) {
        childHandles.push_back(childHandle);
        children->data(childHandles);
        parent->updateState();
    }
}
//=============================================================================
static void
removeChildReference(go_handle parentHandle, go_handle childHandle)
{
    if (parentHandle == HANDLE_ROOT_OBJECT) {
        return;
    }
    GraphicsObject* parent = graphicsObjectFromHandle(parentHandle, false);
    if (!parent) {
        return;
    }
    GOGObjectsProperty* children = dynamic_cast<GOGObjectsProperty*>(
        parent->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (!children) {
        return;
    }
    std::vector<int64> childHandles(children->data());
    auto newEnd = std::remove(childHandles.begin(), childHandles.end(), childHandle);
    if (newEnd != childHandles.end()) {
        childHandles.erase(newEnd, childHandles.end());
        children->data(childHandles);
        parent->updateState();
    }
}
//=============================================================================
static void
setChildren(GraphicsObject* fp, ArrayOf childrenGiven)
{
    if (childrenGiven.isEmpty() && !childrenGiven.isGraphicsObject()) {
        childrenGiven = graphicsObjectVector({});
    }
    ArrayOf childrenToAdd = chartsAsStoredChildren(fp, childrenGiven);
    const int64* dp = static_cast<const int64*>(childrenToAdd.dataPointer());
    for (int i = 0; i < childrenToAdd.elementCount(); i++) {
        validateGO(dp[i]);
    }
    GraphicsObject* gp = nullptr;
    GOGObjectsProperty* hp
        = static_cast<GOGObjectsProperty*>(fp->findProperty(GO_CHILDREN_PROPERTY_NAME_STR));
    std::vector<int64> my_children(hp->data());
    // Children lists only the visible handles: the hidden children left out stay, after the
    // others in their current order. gobjects(0) still removes every child.
    if (!childrenToAdd.isEmpty()) {
        childrenToAdd = withHiddenChildrenKept(fp, childrenToAdd, my_children);
        dp = static_cast<const int64*>(childrenToAdd.dataPointer());
    }
    for (int i = 0; i < my_children.size(); i++) {
        int64 handle = my_children[i];
        if (handle >= HANDLE_OFFSET_OBJECT) {
            GraphicsObject* gp = findGraphicsObject(handle);
            gp->dereference();
        }
    }
    for (int i = 0; i < childrenToAdd.elementCount(); i++) {
        int64 handle = dp[i];
        if (handle >= HANDLE_OFFSET_OBJECT) {
            GraphicsObject* gp = findGraphicsObject(handle);
            gp->reference();
        }
    }
    for (int i = 0; i < my_children.size(); i++) {
        int64 handle = my_children[i];
        if (handle >= HANDLE_OFFSET_OBJECT) {
            gp = findGraphicsObject(handle);
            if (gp->referenceCount() <= 0) {
                // A child dropped here is destroyed without going through
                // deleteGraphicsObject, so the figure has to forget it by hand.
                clearFigureCurrentReferences(handle);
                freeGraphicsObject(handle);
                delete gp;
            }
        }
    }
    // Assigning Children reorders them. A stacking container reports its children top first but
    // stores them back to front, so the list is reversed before it is stored.
    if (stacksChildren(fp) && childrenToAdd.elementCount() > 1) {
        std::vector<int64> ordered;
        ordered.reserve(childrenToAdd.elementCount());
        for (indexType k = childrenToAdd.elementCount(); k > 0; --k) {
            ordered.push_back(dp[k - 1]);
        }
        hp->set(graphicsObjectVector(ordered));
        return;
    }
    hp->set(childrenToAdd);
}
//=============================================================================
static bool
isTextArgument(const ArrayOf& value)
{
    return value.isRowVectorCharacterArray() || value.isScalarStringArray();
}
//=============================================================================
static std::vector<ArrayOfVector>
expandNameValueArguments(const ArrayOfVector& argIn, indexType nbHandles)
{
    std::vector<ArrayOfVector> pairsPerHandle(static_cast<size_t>(nbHandles));
    size_t ptr = 1;
    while (ptr < argIn.size()) {
        const ArrayOf& current = argIn[ptr];
        if (current.isStruct()) {
            appendStructPairs(current, pairsPerHandle);
            ptr++;
            continue;
        }
        const bool isNameCell = current.isCell();
        if (!isNameCell && !isTextArgument(current) && argIn.size() == 2) {
            Error(L"Nelson:set:invalidArgument",
                L"Expected property name/value pairs, a struct or a cell array of property "
                L"names.");
        }
        if (ptr + 1 >= argIn.size()) {
            if (isNameCell && argIn.size() == 2) {
                Error(L"Nelson:set:invalidArgument",
                    L"Expected property name/value pairs, a struct or a cell array of property "
                    L"names.");
            }
            Error(L"Nelson:set:invalidPairs", L"Property names and values must come in pairs.");
        }
        if (isNameCell) {
            if (!argIn[ptr + 1].isCell()) {
                Error(L"Nelson:set:invalidPairs", L"Property names and values must come in pairs.");
            }
            appendCellPairs(current, argIn[ptr + 1], pairsPerHandle);
        } else {
            if (!isTextArgument(current)) {
                Error(L"Nelson:set:invalidPairs", L"Property names and values must come in pairs.");
            }
            for (ArrayOfVector& pairs : pairsPerHandle) {
                pairs.push_back(current);
                pairs.push_back(argIn[ptr + 1]);
            }
        }
        ptr += 2;
    }
    return pairsPerHandle;
}
//=============================================================================
// Each struct element applies its fields in order, to every handle.
static void
appendStructPairs(const ArrayOf& value, std::vector<ArrayOfVector>& pairsPerHandle)
{
    const stringVector names = value.fieldNames();
    std::vector<ArrayOfVector> fieldValues;
    fieldValues.reserve(names.size());
    for (const std::string& name : names) {
        fieldValues.push_back(value.fieldAsList(name));
    }
    const indexType nbStructElements = value.elementCount();
    for (indexType e = 0; e < nbStructElements; e++) {
        for (size_t f = 0; f < names.size(); f++) {
            const ArrayOf nameValue = ArrayOf::characterArray(names[f]);
            for (ArrayOfVector& pairs : pairsPerHandle) {
                pairs.push_back(nameValue);
                pairs.push_back(fieldValues[f][e]);
            }
        }
    }
}
//=============================================================================
// Value cell is 1-by-N (shared) or M-by-N (row k for handle k), N names.
static void
appendCellPairs(
    const ArrayOf& names, const ArrayOf& values, std::vector<ArrayOfVector>& pairsPerHandle)
{
    const indexType nbNames = names.elementCount();
    const ArrayOf* nameElements = static_cast<const ArrayOf*>(names.dataPointer());
    for (indexType n = 0; n < nbNames; n++) {
        const ArrayOf& name = nameElements[n];
        if (!(name.isCharacterArray() || name.isScalarStringArray())
            || name.asWideString().empty()) {
            Error(L"Nelson:set:invalidNameCell",
                L"Property names in a cell array must be non-empty character vectors or string "
                L"scalars.");
        }
    }
    const indexType nbHandles = static_cast<indexType>(pairsPerHandle.size());
    const indexType nbValues = values.elementCount();
    const indexType nbRows = values.dimensions().rows();
    const indexType nbColumns = nbRows == 0 ? 0 : nbValues / nbRows;
    if (nbColumns != nbNames && !(nbRows == 0 && values.dimensions().columns() == nbNames)) {
        if (nbValues != nbNames) {
            Error(L"Nelson:set:nameValueCellMismatch",
                L"Value cell array size does not match the property name cell array.");
        }
        if (nbRows == nbHandles) {
            Error(L"Nelson:set:valueCellPerProperty",
                L"Value cell array must hold one value per property for each handle.");
        }
        Error(L"Nelson:set:valueCellRows",
            L"Value cell array must have one row, or one row per handle.");
    }
    if (nbNames == 0) {
        return;
    }
    if (nbRows != 1 && nbRows != nbHandles) {
        Error(L"Nelson:set:valueCellRows",
            L"Value cell array must have one row, or one row per handle.");
    }
    const ArrayOf* valueElements = static_cast<const ArrayOf*>(values.dataPointer());
    for (indexType h = 0; h < nbHandles; h++) {
        const indexType row = nbRows == 1 ? 0 : h;
        for (indexType n = 0; n < nbNames; n++) {
            pairsPerHandle[h].push_back(ArrayOf::characterArray(nameElements[n].asWideString()));
            pairsPerHandle[h].push_back(valueElements[row + n * nbRows]);
        }
    }
}
//=============================================================================
static bool
sameObjectReferences(const std::vector<int64>& handles, const ArrayOf& value)
{
    if (value.isEmpty()) {
        return handles.empty();
    }
    if (!value.isGraphicsObject() || value.elementCount() != handles.size()) {
        return false;
    }
    const int64* dp = static_cast<const int64*>(value.dataPointer());
    return std::equal(handles.begin(), handles.end(), dp);
}
//=============================================================================
// A change of the radial data of a plot, or of its share in the automatic
// limits, moves the radial limits of its polar axes while they are automatic.
static bool
movesPolarAutoLimits(GraphicsObject* fp, const std::wstring& propname)
{
    if (propname != GO_R_DATA_PROPERTY_NAME_STR
        && propname != GO_AFFECT_AUTO_LIMITS_PROPERTY_NAME_STR) {
        return false;
    }
    GOAxis* axis = fp->getParentAxis();
    if (!axis || !axis->isPolarAxes()) {
        return false;
    }
    GOGenericProperty* mode = axis->findProperty(GO_R_LIM_MODE_PROPERTY_NAME_STR, false);
    return !mode || axis->isAuto(GO_R_LIM_MODE_PROPERTY_NAME_STR);
}
//=============================================================================
// The groups of a parallelplot drawn from a table come from its GroupVariable: only the
// refresh that reads that variable sets GroupData.
static void
checkTableChartGroupData(GraphicsObject* fp, const std::wstring& propname)
{
    if (chartRefreshInProgress || propname != GO_GROUP_DATA_PROPERTY_NAME_STR
        || !fp->isType(GO_PROPERTY_VALUE_PARALLEL_PLOT_STR)) {
        return;
    }
    auto* source = dynamic_cast<GOSourceTableProperty*>(
        fp->findProperty(GO_SOURCE_TABLE_PROPERTY_NAME_STR, false));
    if (source && source->hasTable()) {
        Error(L"Nelson:parallelplot:tableGroupData",
            L"GroupData of a parallelplot drawn from a table is set through GroupVariable.");
    }
}
//=============================================================================
static void
repaintOrDefer(GOFigure* fig, bool defer, std::vector<int64>& figuresToRepaint)
{
    if (!defer) {
        fig->repaint();
        return;
    }
    int64 handle = findGraphicsObjectHandle(fig);
    if (handle == -1) {
        fig->repaint();
        return;
    }
    if (std::find(figuresToRepaint.begin(), figuresToRepaint.end(), handle)
        == figuresToRepaint.end()) {
        figuresToRepaint.push_back(handle);
    }
}
//=============================================================================
bool
pointerSetInCall(const std::vector<std::wstring>& namesSetInCall)
{
    for (const std::wstring& name : namesSetInCall) {
        if (name == GO_POINTER_PROPERTY_NAME_STR
            || name == GO_POINTER_SHAPE_C_DATA_PROPERTY_NAME_STR
            || name == GO_POINTER_SHAPE_HOT_SPOT_PROPERTY_NAME_STR) {
            return true;
        }
    }
    return false;
}
//=============================================================================
static ArrayOf
withHiddenChildrenKept(GraphicsObject* fp, const ArrayOf& given, const std::vector<int64>& stored)
{
    const int64* dp = static_cast<const int64*>(given.dataPointer());
    std::vector<int64> ordered(dp, dp + given.elementCount());
    const size_t givenCount = ordered.size();
    // the stored list of a stacking container runs back to front
    std::vector<int64> reported(stored);
    if (stacksChildren(fp)) {
        std::reverse(reported.begin(), reported.end());
    }
    for (int64 handle : reported) {
        if (handle < HANDLE_OFFSET_OBJECT
            || std::find(ordered.begin(), ordered.begin() + givenCount, handle)
                != ordered.begin() + givenCount) {
            continue;
        }
        GraphicsObject* child = findGraphicsObject(handle, false);
        if (child != nullptr && !isHandleVisible(child) && !isDecorationOf(fp, handle)) {
            ordered.push_back(handle);
        }
    }
    if (ordered.size() == givenCount) {
        return given;
    }
    return graphicsObjectVector(ordered);
}
//=============================================================================
// the title and labels of an axes are not its children: a list without them lets them go
static bool
isDecorationOf(GraphicsObject* fp, int64 handle)
{
    for (const wchar_t* name :
        { GO_TITLE_PROPERTY_NAME_STR, GO_SUBTITLE_PROPERTY_NAME_STR, GO_X_LABEL_PROPERTY_NAME_STR,
            GO_Y_LABEL_PROPERTY_NAME_STR, GO_Z_LABEL_PROPERTY_NAME_STR }) {
        auto* property = dynamic_cast<GOGObjectsProperty*>(fp->findProperty(name, false));
        if (property != nullptr) {
            const std::vector<int64> handles = property->data();
            if (std::find(handles.begin(), handles.end(), handle) != handles.end()) {
                return true;
            }
        }
    }
    return false;
}
//=============================================================================
static void
raiseCurrentAxes(GraphicsObject* fig)
{
    const int64 current = fig->findGoProperty(GO_CURRENT_AXES_PROPERTY_NAME_STR);
    GraphicsObject* axes = findGraphicsObject(current, false);
    if (dynamic_cast<GOAxis*>(axes) == nullptr) {
        return;
    }
    const int64 parentHandle = axes->findGoProperty(GO_PARENT_PROPERTY_NAME_STR);
    // a figure handle is a small number, any other object one past the object offset
    GraphicsObject* parent = parentHandle >= HANDLE_OFFSET_OBJECT
        ? findGraphicsObject(parentHandle, false)
        : static_cast<GraphicsObject*>(findGOFigure(parentHandle));
    raiseAxesAmongChildren(parent != nullptr ? parent : fig, current);
}
//=============================================================================
static bool
isDeferredAxesUpdate(GraphicsObject* fp, const std::vector<std::wstring>& namesSetInCall)
{
    GOAxis* axis = dynamic_cast<GOAxis*>(fp);
    if (axis == nullptr || axis->isPolarAxes() || axis->usesUiAxesLayout()
        || namesSetInCall.empty()) {
        return false;
    }
    static const std::unordered_set<std::wstring> deferred = { GO_COLOR_PROPERTY_NAME_STR,
        GO_BOX_PROPERTY_NAME_STR, GO_LAYER_PROPERTY_NAME_STR, GO_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_TICK_DIR_PROPERTY_NAME_STR, GO_TICK_LENGTH_PROPERTY_NAME_STR,
        GO_FONT_SIZE_PROPERTY_NAME_STR, GO_FONT_NAME_PROPERTY_NAME_STR,
        GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_FONT_ANGLE_PROPERTY_NAME_STR,
        GO_GRID_COLOR_PROPERTY_NAME_STR, GO_GRID_ALPHA_PROPERTY_NAME_STR,
        GO_GRID_LINE_STYLE_PROPERTY_NAME_STR, GO_GRID_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_MINOR_GRID_COLOR_PROPERTY_NAME_STR, GO_MINOR_GRID_ALPHA_PROPERTY_NAME_STR,
        GO_MINOR_GRID_LINE_STYLE_PROPERTY_NAME_STR, GO_C_LIM_PROPERTY_NAME_STR,
        GO_X_GRID_PROPERTY_NAME_STR, GO_Y_GRID_PROPERTY_NAME_STR, GO_Z_GRID_PROPERTY_NAME_STR,
        GO_X_MINOR_GRID_PROPERTY_NAME_STR, GO_Y_MINOR_GRID_PROPERTY_NAME_STR,
        GO_Z_MINOR_GRID_PROPERTY_NAME_STR, GO_X_MINOR_TICK_PROPERTY_NAME_STR,
        GO_Y_MINOR_TICK_PROPERTY_NAME_STR, GO_Z_MINOR_TICK_PROPERTY_NAME_STR,
        GO_X_COLOR_PROPERTY_NAME_STR, GO_Y_COLOR_PROPERTY_NAME_STR, GO_Z_COLOR_PROPERTY_NAME_STR,
        GO_X_DIR_PROPERTY_NAME_STR, GO_Y_DIR_PROPERTY_NAME_STR, GO_Z_DIR_PROPERTY_NAME_STR,
        GO_X_LIM_PROPERTY_NAME_STR, GO_Y_LIM_PROPERTY_NAME_STR, GO_Z_LIM_PROPERTY_NAME_STR,
        GO_X_TICK_PROPERTY_NAME_STR, GO_Y_TICK_PROPERTY_NAME_STR, GO_Z_TICK_PROPERTY_NAME_STR,
        GO_X_TICK_LABEL_PROPERTY_NAME_STR, GO_Y_TICK_LABEL_PROPERTY_NAME_STR,
        GO_Z_TICK_LABEL_PROPERTY_NAME_STR, GO_CHILDREN_PROPERTY_NAME_STR };
    for (const std::wstring& name : namesSetInCall) {
        if (deferred.count(name) == 0) {
            return false;
        }
    }
    return true;
}
//=============================================================================
// Deferred edits of an axes are applied before an edit applied at once, so a mode set
// after a value (xlim auto after XLim) keeps its order.
static void
settleAxesBeforeImmediateEdit(GraphicsObject* fp, const ArrayOfVector& pairs)
{
    // a ruler edit reads the ruler kind and limits its axes copies to it
    if (GORuler* ruler = dynamic_cast<GORuler*>(fp)) {
        GOAxis* rulerAxis
            = dynamic_cast<GOAxis*>(findGraphicsObject(ruler->getAxisHandle(), false));
        if (rulerAxis != nullptr) {
            rulerAxis->updateStateIfDirty();
        }
        return;
    }
    GOAxis* axis = dynamic_cast<GOAxis*>(fp);
    if (axis == nullptr || !axis->isStateDirty()) {
        return;
    }
    std::vector<std::wstring> names;
    for (size_t k = 0; k + 1 < pairs.size(); k += 2) {
        if (!pairs[k].isRowVectorCharacterArray() && !pairs[k].isScalarStringArray()) {
            names.clear();
            break;
        }
        names.push_back(canonicalObjectPropertyName(fp, pairs[k].asWideString()));
    }
    if (!isDeferredAxesUpdate(fp, names)) {
        axis->updateStateIfDirty();
    }
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
