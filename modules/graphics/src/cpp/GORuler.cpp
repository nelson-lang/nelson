//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
#include "GORuler.hpp"
#include "GOAxis.hpp"
#include "GOPolarAxes.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GOHelpers.hpp"
#include "GOColorProperty.hpp"
#include "GOLinearLogProperty.hpp"
#include "GONormalReverseProperty.hpp"
#include "GOVectorProperty.hpp"
#include "GOStringVectorProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOVectorTwoDoubleProperty.hpp"
#include "GOStringAutoManualProperty.hpp"
#include "GOStringOnOffProperty.hpp"
#include "GOStringProperty.hpp"
#include "GOArrayOfProperty.hpp"
#include "GOScalarDoubleProperty.hpp"
#include "GOFontAngleProperty.hpp"
#include "GOFontWeightProperty.hpp"
#include "GOFontUnitsProperty.hpp"
#include "GOTickDirectionProperty.hpp"
#include "GOUnitsProperty.hpp"
#include "GOCommonProperties.hpp"
#include "GOTextInterpreterProperty.hpp"
#include "GOAlignHorizProperty.hpp"
#include "GOCallbackProperty.hpp"
//=============================================================================
namespace Nelson {
//=============================================================================
const std::vector<const wchar_t*>&
rulerMappedPropertyNames()
{
    // Each one is paired with the axes property it mirrors in
    // GOAxis::axesPropertyForRulerProperty, which also pushes an edit back.
    static const std::vector<const wchar_t*> names = { GO_LIMITS_PROPERTY_NAME_STR,
        GO_LIMITS_MODE_PROPERTY_NAME_STR, GO_COLOR_PROPERTY_NAME_STR, GO_SCALE_PROPERTY_NAME_STR,
        GO_DIRECTION_PROPERTY_NAME_STR, GO_TICK_VALUES_PROPERTY_NAME_STR,
        GO_TICK_VALUES_MODE_PROPERTY_NAME_STR, GO_TICK_LABELS_PROPERTY_NAME_STR,
        GO_TICK_LABELS_MODE_PROPERTY_NAME_STR, GO_FONT_SIZE_PROPERTY_NAME_STR,
        GO_FONT_NAME_PROPERTY_NAME_STR, GO_FONT_WEIGHT_PROPERTY_NAME_STR,
        GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_TICK_DIRECTION_PROPERTY_NAME_STR,
        GO_TICK_DIRECTION_MODE_PROPERTY_NAME_STR, GO_TICK_LENGTH_PROPERTY_NAME_STR,
        GO_FONT_UNITS_PROPERTY_NAME_STR, GO_LINE_WIDTH_PROPERTY_NAME_STR,
        GO_TICK_DIR_PROPERTY_NAME_STR, GO_GRID_COLOR_PROPERTY_NAME_STR,
        GO_GRID_ALPHA_PROPERTY_NAME_STR, GO_BOX_PROPERTY_NAME_STR, GO_UNITS_PROPERTY_NAME_STR,
        GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, GO_EXPONENT_PROPERTY_NAME_STR,
        GO_EXPONENT_MODE_PROPERTY_NAME_STR, GO_TICK_LABEL_ROTATION_PROPERTY_NAME_STR,
        GO_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR, GO_TICK_LABEL_COLOR_PROPERTY_NAME_STR,
        GO_MINOR_TICK_PROPERTY_NAME_STR, GO_MINOR_TICK_VALUES_PROPERTY_NAME_STR,
        GO_MINOR_TICK_VALUES_MODE_PROPERTY_NAME_STR, GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR,
        GO_LABEL_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR,
        GO_TICK_LABEL_FORMAT_MODE_PROPERTY_NAME_STR, GO_SECONDARY_LABEL_FORMAT_PROPERTY_NAME_STR,
        GO_SECONDARY_LABEL_FORMAT_MODE_PROPERTY_NAME_STR };
    return names;
}
//=============================================================================
GORuler::GORuler()
{
    constructProperties();
    setupDefaults();
    showKindProperties();
}
//=============================================================================
GORuler::~GORuler() = default;
//=============================================================================
std::wstring
GORuler::getType()
{
    if (m_valueKind == RULER_VALUE_DATETIME) {
        return GO_PROPERTY_VALUE_DATETIME_RULER_STR;
    }
    if (m_valueKind == RULER_VALUE_DURATION) {
        return GO_PROPERTY_VALUE_DURATION_RULER_STR;
    }
    if (m_valueKind == RULER_VALUE_CATEGORICAL) {
        return GO_PROPERTY_VALUE_CATEGORICAL_RULER_STR;
    }
    return GO_PROPERTY_VALUE_NUMERIC_RULER_STR;
}
//=============================================================================
std::string
GORuler::getClassName()
{
    if (m_valueKind == RULER_VALUE_DATETIME) {
        return GO_CLASS_NAME_DATETIME_RULER_STR;
    }
    if (m_valueKind == RULER_VALUE_DURATION) {
        return GO_CLASS_NAME_DURATION_RULER_STR;
    }
    if (m_valueKind == RULER_VALUE_CATEGORICAL) {
        return GO_CLASS_NAME_CATEGORICAL_RULER_STR;
    }
    return GO_CLASS_NAME_NUMERIC_RULER_STR;
}
//=============================================================================
void
GORuler::setValueKind(int valueKind)
{
    m_valueKind = (valueKind == RULER_VALUE_DATETIME || valueKind == RULER_VALUE_DURATION
                      || valueKind == RULER_VALUE_CATEGORICAL)
        ? valueKind
        : RULER_VALUE_NUMERIC;
    // Keeps Type in step with getType() so get(ruler,'Type') reports the current kind.
    GOStringProperty* typeProperty
        = static_cast<GOStringProperty*>(findProperty(GO_TYPE_PROPERTY_NAME_STR, false));
    if (typeProperty) {
        typeProperty->data(getType());
        clearChanged(GO_TYPE_PROPERTY_NAME_STR);
    }
    showKindProperties();
}
//=============================================================================
// get lists Categories on a categorical ruler, and the date settings on a datetime ruler
void
GORuler::showKindProperties()
{
    const bool categorical = m_valueKind == RULER_VALUE_CATEGORICAL;
    const bool dates = m_valueKind == RULER_VALUE_DATETIME;
    setPropertyVisible(GO_CATEGORIES_PROPERTY_NAME_STR, categorical);
    for (const wchar_t* name :
        { GO_REFERENCE_DATE_PROPERTY_NAME_STR, GO_SECONDARY_LABEL_FORMAT_PROPERTY_NAME_STR,
            GO_SECONDARY_LABEL_FORMAT_MODE_PROPERTY_NAME_STR,
            GO_TICK_LABEL_FORMAT_MODE_PROPERTY_NAME_STR }) {
        setPropertyVisible(name, dates);
    }
}
//=============================================================================
void
GORuler::constructProperties()
{
    registerProperty(new GOColorProperty, GO_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GONormalReverseProperty, GO_DIRECTION_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_LABEL_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_SECONDARY_LABEL_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOTwoVectorProperty, GO_LIMITS_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_LIMITS_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_PARENT_PROPERTY_NAME_STR);
    registerProperty(new GOGObjectsProperty, GO_CHILDREN_PROPERTY_NAME_STR);
    registerProperty(new GOLinearLogProperty, GO_SCALE_PROPERTY_NAME_STR);
    // Tag, UserData, Type and the shared axes state below are hidden, as get lists them
    registerProperty(new GOStringProperty, GO_TAG_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOVectorProperty, GO_TICK_VALUES_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_TICK_VALUES_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringVectorProperty(true), GO_TICK_LABELS_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_TICK_LABELS_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOArrayOfProperty, GO_USER_DATA_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOOnOffProperty, GO_VISIBLE_PROPERTY_NAME_STR);
    // Font, TickDir and TickLength mirror the parent axes.
    registerProperty(new GOScalarProperty, GO_FONT_SIZE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_FONT_NAME_PROPERTY_NAME_STR);
    registerProperty(new GOFontWeightProperty, GO_FONT_WEIGHT_PROPERTY_NAME_STR);
    registerProperty(new GOFontAngleProperty, GO_FONT_ANGLE_PROPERTY_NAME_STR);
    registerProperty(new GOTickDirectionProperty, GO_TICK_DIRECTION_PROPERTY_NAME_STR);
    registerProperty(new GOTwoVectorProperty, GO_TICK_LENGTH_PROPERTY_NAME_STR);
    // Shared parent axes state. The plotly export reads it from the ruler on the yyaxis path.
    registerProperty(new GOFontUnitsProperty, GO_FONT_UNITS_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOScalarProperty, GO_LINE_WIDTH_PROPERTY_NAME_STR);
    registerProperty(new GOTickDirectionProperty, GO_TICK_DIR_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOColorProperty, GO_GRID_COLOR_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOScalarProperty(0, 1), GO_GRID_ALPHA_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOOnOffProperty, GO_BOX_PROPERTY_NAME_STR, true, false);
    registerProperty(new GOUnitsProperty, GO_UNITS_PROPERTY_NAME_STR, true, false);
    // Type reports the ruler kind (numericruler / datetimeruler); read-only, kept
    // in step with getType() by setValueKind().
    registerProperty(new GOStringProperty, GO_TYPE_PROPERTY_NAME_STR, false, false);
    // Date/datetime display format. Empty on a numeric ruler; the parent axes
    // fills it when the side is in datetime mode, and a user edit maps back to the
    // axes *TickLabelFormat.
    registerProperty(new GOStringProperty, GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR);
    // Power of ten shared by the tick labels: chosen by the axes, or given by the user.
    registerProperty(new GOScalarProperty, GO_EXPONENT_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_EXPONENT_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOScalarProperty, GO_TICK_LABEL_ROTATION_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOColorProperty, GO_TICK_LABEL_COLOR_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_MINOR_TICK_PROPERTY_NAME_STR);
    registerProperty(new GOVectorProperty, GO_MINOR_TICK_VALUES_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_MINOR_TICK_VALUES_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_TICK_DIRECTION_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOTextInterpreterProperty, GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR);
    registerProperty(new GOAlignHorizProperty, GO_LABEL_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR);
    registerProperty(new GOOnOffProperty, GO_FONT_SMOOTHING_PROPERTY_NAME_STR);
    registerProperty(new GOCallbackProperty, GO_LIMITS_CHANGED_FCN_PROPERTY_NAME_STR);
    registerProperty(new GOHandleVisibilityProperty, GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_TICK_LABEL_FORMAT_MODE_PROPERTY_NAME_STR);
    registerProperty(new GOStringProperty, GO_SECONDARY_LABEL_FORMAT_PROPERTY_NAME_STR);
    registerProperty(new GOAutoManualProperty, GO_SECONDARY_LABEL_FORMAT_MODE_PROPERTY_NAME_STR);
    // a serial day number, shown as a datetime by get
    registerProperty(new GOArrayOfProperty, GO_REFERENCE_DATE_PROPERTY_NAME_STR);
    // names of the categories a categorical ruler shows, from its parent axes
    registerProperty(new GOStringVectorProperty(true), GO_CATEGORIES_PROPERTY_NAME_STR, false);
    sortProperties();
}
//=============================================================================
void
GORuler::setupDefaults()
{
    setThreeVectorDefault(GO_COLOR_PROPERTY_NAME_STR, 0, 0, 0);
    setRestrictedStringDefault(GO_DIRECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setTwoVectorDefault(GO_LIMITS_PROPERTY_NAME_STR, 0, 1);
    setRestrictedStringDefault(GO_LIMITS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LINEAR_STR);
    setStringDefault(GO_TAG_PROPERTY_NAME_STR, L"");
    setRestrictedStringDefault(GO_TICK_VALUES_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_TICK_LABELS_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(GO_VISIBLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setScalarDoubleDefault(GO_FONT_SIZE_PROPERTY_NAME_STR, 10);
    setStringDefault(GO_FONT_NAME_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_HELVETICA_STR);
    setRestrictedStringDefault(GO_FONT_WEIGHT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_FONT_ANGLE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMAL_STR);
    setRestrictedStringDefault(GO_TICK_DIRECTION_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_IN_STR);
    setTwoVectorDefault(GO_TICK_LENGTH_PROPERTY_NAME_STR, 0.01, 0.025);
    setRestrictedStringDefault(GO_FONT_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_POINTS_STR);
    setScalarDoubleDefault(GO_LINE_WIDTH_PROPERTY_NAME_STR, 0.5);
    setRestrictedStringDefault(GO_TICK_DIR_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_IN_STR);
    setThreeVectorDefault(GO_GRID_COLOR_PROPERTY_NAME_STR, 0.15, 0.15, 0.15);
    setScalarDoubleDefault(GO_GRID_ALPHA_PROPERTY_NAME_STR, 0.15);
    setRestrictedStringDefault(GO_BOX_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(GO_UNITS_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_NORMALIZED_STR);
    setStringDefault(GO_TYPE_PROPERTY_NAME_STR, getType());
    setStringDefault(GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR, L"");
    setScalarDoubleDefault(GO_EXPONENT_PROPERTY_NAME_STR, 0);
    setRestrictedStringDefault(GO_EXPONENT_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setScalarDoubleDefault(GO_TICK_LABEL_ROTATION_PROPERTY_NAME_STR, 0);
    setRestrictedStringDefault(
        GO_TICK_LABEL_ROTATION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setThreeVectorDefault(GO_TICK_LABEL_COLOR_PROPERTY_NAME_STR, 0.129411764705882,
        0.129411764705882, 0.129411764705882);
    setRestrictedStringDefault(GO_MINOR_TICK_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(
        GO_MINOR_TICK_VALUES_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(
        GO_TICK_DIRECTION_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setRestrictedStringDefault(
        GO_TICK_LABEL_INTERPRETER_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_TEX_STR);
    setRestrictedStringDefault(
        GO_LABEL_HORIZONTAL_ALIGNMENT_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_CENTER_STR);
    setRestrictedStringDefault(GO_FONT_SMOOTHING_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
    setRestrictedStringDefault(GO_HANDLE_VISIBILITY_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_OFF_STR);
    setRestrictedStringDefault(
        GO_TICK_LABEL_FORMAT_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
    setStringDefault(GO_SECONDARY_LABEL_FORMAT_PROPERTY_NAME_STR, L"");
    setRestrictedStringDefault(
        GO_SECONDARY_LABEL_FORMAT_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_AUTO_STR);
}
//=============================================================================
void
GORuler::paintMe(RenderInterface& gc)
{
    // The parent axes renders both rulers; a ruler never paints itself.
}
//=============================================================================
void
GORuler::linkToAxis(int64 axisHandle, int side, int axisKind)
{
    m_axisHandle = axisHandle;
    m_side = side;
    m_axisKind = axisKind;
    std::vector<int64> parent = { axisHandle };
    static_cast<GOGObjectsProperty*>(findProperty(GO_PARENT_PROPERTY_NAME_STR))->data(parent);
    // the construction default is no user choice: a first TickLabelFormat set must see it unset
    clearChanged(GO_TICK_LABEL_FORMAT_MODE_PROPERTY_NAME_STR);
}
//=============================================================================
void
GORuler::updateState()
{
    if (m_axisHandle == -1) {
        return;
    }
    GOAxis* axis = dynamic_cast<GOAxis*>(findGraphicsObject(m_axisHandle, false));
    if (!axis) {
        return;
    }
    GOPolarAxes* polar = dynamic_cast<GOPolarAxes*>(axis);
    // datetime, categorical and polar rulers are linear only
    if (hasChanged(GO_SCALE_PROPERTY_NAME_STR)
        && stringCheck(GO_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LOG_STR)
        && (m_valueKind == RULER_VALUE_DATETIME || m_valueKind == RULER_VALUE_CATEGORICAL
            || (polar && (m_axisKind == RULER_AXIS_THETA || m_axisKind == RULER_AXIS_R)))) {
        setRestrictedStringDefault(GO_SCALE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_LINEAR_STR);
        clearChanged(GO_SCALE_PROPERTY_NAME_STR);
        Error(L"Nelson:graphics:rulerLogScale", L"This ruler does not support a log scale.");
    }
    bool changed = false;
    for (const wchar_t* name : rulerMappedPropertyNames()) {
        if (hasChanged(name)) {
            if (polar && (m_axisKind == RULER_AXIS_THETA || m_axisKind == RULER_AXIS_R)) {
                // a format given to a polar ruler replaces its automatic one
                if (std::wstring(name) == GO_TICK_LABEL_FORMAT_PROPERTY_NAME_STR
                    && !hasChanged(GO_TICK_LABEL_FORMAT_MODE_PROPERTY_NAME_STR)) {
                    setRestrictedStringDefault(
                        GO_TICK_LABEL_FORMAT_MODE_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_MANUAL_STR);
                }
                polar->applyPolarRulerProperty(m_axisKind, name, findProperty(name)->get());
            } else {
                axis->applyRulerSideProperty(m_axisKind, m_side, name, findProperty(name)->get());
            }
            clearChanged(name);
            changed = true;
        }
    }
    if (hasChanged(GO_VISIBLE_PROPERTY_NAME_STR)) {
        // the label of a ruler follows its visibility
        GOGObjectsProperty* lp
            = static_cast<GOGObjectsProperty*>(findProperty(GO_LABEL_PROPERTY_NAME_STR, false));
        GraphicsObject* label
            = (lp && !lp->data().empty()) ? findGraphicsObject(lp->data()[0], false) : nullptr;
        if (label) {
            label->setRestrictedStringDefault(
                GO_VISIBLE_PROPERTY_NAME_STR, findStringProperty(GO_VISIBLE_PROPERTY_NAME_STR));
        }
        clearChanged(GO_VISIBLE_PROPERTY_NAME_STR);
        changed = true;
    }
    if (changed) {
        axis->updateState();
        GOFigure* fig = axis->getParentFigure();
        if (fig) {
            fig->setRenderingStateInvalid(true);
            if (!fig->isDrawLater()) {
                fig->repaint();
            }
        }
    }
}
//=============================================================================
void
GORuler::notifyLimitsChanged(
    const std::vector<double>& oldLimits, const std::vector<double>& newLimits)
{
    GOCallbackProperty* callback = dynamic_cast<GOCallbackProperty*>(
        findProperty(GO_LIMITS_CHANGED_FCN_PROPERTY_NAME_STR, false));
    if (!callback || oldLimits == newLimits) {
        return;
    }
    ArrayOf current = callback->get();
    if (current.isEmpty()) {
        return;
    }
    wstringVector fieldNames = { L"OldLimits", L"NewLimits" };
    ArrayOfVector fieldValues;
    fieldValues << ArrayOf::doubleRowVector(oldLimits);
    fieldValues << ArrayOf::doubleRowVector(newLimits);
    callback->pushEvent(this, L"LimitsChanged", L"LimitsChanged", fieldNames, fieldValues);
}
//=============================================================================
} // namespace Nelson
//=============================================================================
