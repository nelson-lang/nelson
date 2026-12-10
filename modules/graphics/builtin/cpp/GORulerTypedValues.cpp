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
#include <cstring>
#include <map>
#include <utility>
#include "GORulerTypedValues.hpp"
#include "Error.hpp"
#include "ErrorID.hpp"
#include "i18n.hpp"
#include "GOAxis.hpp"
#include "GOCategoricalVectorProperty.hpp"
#include "GOGObjectsProperty.hpp"
#include "GOHelpers.hpp"
#include "GOPrivateFunctions.hpp"
#include "GOPropertyNames.hpp"
#include "GOPropertyValues.hpp"
#include "GORuler.hpp"
#include "GOStringProperty.hpp"
//=============================================================================
namespace Nelson::GraphicsGateway {
//=============================================================================
namespace {
    struct RulerTyping
    {
        GOAxis* axis = nullptr;
        std::wstring axisName;
        std::wstring kind;
        // limits or ticks of the axis itself, not data drawn along it
        bool limits = false;
        // a length along the axis (a bin width), not a position
        bool width = false;
        // the ticks of the axis, which a year spacing shows in their own label format
        bool ticks = false;
    };
    // A data value given with its type is read back as given (its own categories and
    // format) for as long as the numbers stored from it stay the same.
    struct GivenValue
    {
        ArrayOf numbers;
        ArrayOf given;
        // for a value converted on reading: the kind, unit and format it was converted
        // with; empty for a value given to set
        std::wstring conversion;
    };
    std::map<std::pair<int64, std::wstring>, GivenValue> givenValues;
}
//=============================================================================
static bool
rulerTypingOf(GraphicsObject* fp, const std::wstring& propname, RulerTyping& typing);
//=============================================================================
static ArrayOf
convertedRulerValue(
    Evaluator* eval, const char* functionName, const RulerTyping& typing, const ArrayOf& value);
//=============================================================================
static bool
sameNumbers(const ArrayOf& a, const ArrayOf& b);
//=============================================================================
static GOAxis*
firstChildAxes(GraphicsObject* fp);
//=============================================================================
static std::wstring
conversionSignature(const RulerTyping& typing);
//=============================================================================
static void
rememberValue(const std::pair<int64, std::wstring>& key, const GivenValue& entry);
//=============================================================================
ArrayOf
rulerTypedPropertyValue(
    Evaluator* eval, GraphicsObject* fp, const std::wstring& propname, const ArrayOf& value)
{
    if (!(value.isNumeric() || value.isLogical()) || value.isSparse()) {
        return value;
    }
    RulerTyping typing;
    if (!rulerTypingOf(fp, propname, typing)) {
        return value;
    }
    // a stacked plot of tables has no x data of its own
    if (value.isEmpty() && fp->isType(GO_PROPERTY_VALUE_STACKED_LINE_CHART_STR)) {
        return value;
    }
    const std::pair<int64, std::wstring> key { findGraphicsObjectHandle(fp), propname };
    const std::wstring conversion = conversionSignature(typing);
    auto found = givenValues.find(key);
    if (found != givenValues.end()) {
        if (sameNumbers(found->second.numbers, value)
            && (found->second.conversion.empty() || found->second.conversion == conversion)) {
            return found->second.given;
        }
        givenValues.erase(found);
    }
    // the conversion goes through the interpreter: it is kept for the next reading
    ArrayOf typed = convertedRulerValue(eval, "rulerTypedValue", typing, value);
    rememberValue(key, { value, typed, conversion });
    return typed;
}
//=============================================================================
ArrayOf
rulerNumericPropertyValue(
    Evaluator* eval, GraphicsObject* fp, const std::wstring& propname, const ArrayOf& value)
{
    RulerTyping typing;
    const bool numeric = value.isNumeric() || value.isLogical();
    if (numeric && value.isEmpty()) {
        return value;
    }
    if (!rulerTypingOf(fp, propname, typing)) {
        return value;
    }
    if (numeric) {
        if (!typing.limits) {
            // numbers given as data read back as numbers
            rememberValue({ findGraphicsObjectHandle(fp), propname }, { value, value, L"" });
            return value;
        }
        Error(L"Nelson:graphics:expectedRulerValues",
            L"Value must be %s values shown by the ruler.", typing.kind);
    }
    ArrayOf numbers = convertedRulerValue(eval, "rulerNumericValue", typing, value);
    // categorical limits keep their own categorical value
    if (typing.limits && typing.kind == L"categorical") {
        return numbers;
    }
    // A duration in another format, or a category the axis does not show, is kept.
    rememberValue({ findGraphicsObjectHandle(fp), propname }, { numbers, value, L"" });
    return numbers;
}
//=============================================================================
static std::wstring
axisLetter(int axisKind)
{
    switch (axisKind) {
    case RULER_AXIS_X:
        return L"X";
    case RULER_AXIS_Y:
        return L"Y";
    case RULER_AXIS_Z:
        return L"Z";
    default:
        return L"";
    }
}
//=============================================================================
static bool
isAxisProperty(const std::wstring& propname, const wchar_t* suffix)
{
    return propname.size() == wcslen(suffix) + 1
        && (propname[0] == L'X' || propname[0] == L'Y' || propname[0] == L'Z')
        && propname.compare(1, std::wstring::npos, suffix) == 0;
}
//=============================================================================
// The axes and the axis along which the property lies, and the kind of values shown there.
static bool
rulerTypingOf(GraphicsObject* fp, const std::wstring& propname, RulerTyping& typing)
{
    bool typesCategorical = true;
    if (auto* axis = dynamic_cast<GOAxis*>(fp)) {
        if (!isAxisProperty(propname, L"Lim") && !isAxisProperty(propname, L"Tick")) {
            return false;
        }
        typing.axis = axis;
        typing.axisName = propname.substr(0, 1);
        typing.limits = true;
        typing.ticks = isAxisProperty(propname, L"Tick");
    } else if (auto* ruler = dynamic_cast<GORuler*>(fp)) {
        if (propname != GO_LIMITS_PROPERTY_NAME_STR
            && propname != GO_TICK_VALUES_PROPERTY_NAME_STR) {
            return false;
        }
        typing.axis = dynamic_cast<GOAxis*>(findGraphicsObject(ruler->getAxisHandle(), false));
        typing.axisName = axisLetter(ruler->getAxisKind());
        typing.limits = true;
        typing.ticks = propname == GO_TICK_VALUES_PROPERTY_NAME_STR;
    } else if (fp->isType(GO_PROPERTY_VALUE_HISTOGRAM_STR)) {
        // the bins of a histogram lie along the axis of its orientation
        typing.width = propname == GO_BIN_WIDTH_PROPERTY_NAME_STR;
        if (!typing.width && propname != GO_DATA_PROPERTY_NAME_STR
            && propname != GO_BIN_EDGES_PROPERTY_NAME_STR
            && propname != GO_BIN_LIMITS_PROPERTY_NAME_STR) {
            return false;
        }
        // only the data of a categorical histogram are categories
        typesCategorical = propname == GO_DATA_PROPERTY_NAME_STR;
        typing.axis = fp->getParentAxis();
        typing.axisName
            = fp->stringCheck(GO_ORIENTATION_PROPERTY_NAME_STR, L"horizontal") ? L"Y" : L"X";
    } else if (fp->isType(GO_PROPERTY_VALUE_DATATIP_STR)) {
        // a data tip sits at a point of its series, in the units of its axes
        if (propname != GO_X_PROPERTY_NAME_STR && propname != GO_Y_PROPERTY_NAME_STR
            && propname != GO_Z_PROPERTY_NAME_STR) {
            return false;
        }
        GraphicsObject* owner
            = findGraphicsObject(fp->findGoProperty(GO_PARENT_PROPERTY_NAME_STR), false);
        typing.axis = owner != nullptr ? owner->getParentAxis() : nullptr;
        typing.axisName = propname;
    } else if (fp->isType(GO_PROPERTY_VALUE_STACKED_LINE_CHART_STR)) {
        // the panels of a stacked plot share the x-axis of the chart
        if (propname != GO_X_LIMITS_PROPERTY_NAME_STR && propname != GO_X_DATA_PROPERTY_NAME_STR) {
            return false;
        }
        typing.axis = firstChildAxes(fp);
        typing.axisName = L"X";
        typing.limits = propname == GO_X_LIMITS_PROPERTY_NAME_STR;
    } else {
        // the end points of bars read as dates or durations, not as categories
        const bool endPoints = isAxisProperty(propname, L"EndPoints");
        if (!isAxisProperty(propname, L"Data") && !endPoints) {
            return false;
        }
        typesCategorical = !endPoints;
        typing.axis = fp->getParentAxis();
        typing.axisName = propname.substr(0, 1);
        // the data of a horizontal bar or violin runs along the other axis
        const bool horizontalBar = fp->isType(GO_PROPERTY_VALUE_BAR_STR)
            && fp->stringCheck(GO_HORIZONTAL_PROPERTY_NAME_STR, GO_PROPERTY_VALUE_ON_STR);
        const bool horizontalViolin = fp->isType(GO_PROPERTY_VALUE_VIOLIN_PLOT_STR)
            && fp->stringCheck(GO_ORIENTATION_PROPERTY_NAME_STR, L"horizontal");
        if (horizontalBar || horizontalViolin) {
            if (typing.axisName == L"X") {
                typing.axisName = L"Y";
            } else if (typing.axisName == L"Y") {
                typing.axisName = L"X";
            }
        }
    }
    if (typing.axis == nullptr || typing.axisName.empty() || typing.axis->isPolarAxes()) {
        return false;
    }
    auto* scaleKind = dynamic_cast<GOStringProperty*>(
        typing.axis->findProperty(typing.axisName + L"AxisScaleKind", false));
    const std::wstring kind = scaleKind != nullptr ? scaleKind->data() : std::wstring();
    if (kind == L"datetime" || kind == L"duration") {
        typing.kind = kind;
        return true;
    }
    if (!typesCategorical) {
        return false;
    }
    auto* ticks = dynamic_cast<GOCategoricalVectorProperty*>(
        typing.axis->findProperty(typing.axisName + L"Tick", false));
    if (ticks == nullptr || ticks->categoryNames().empty()) {
        return false;
    }
    typing.kind = L"categorical";
    return true;
}
//=============================================================================
static ArrayOf
convertedRulerValue(
    Evaluator* eval, const char* functionName, const RulerTyping& typing, const ArrayOf& value)
{
    FunctionDefPtr funcDef = nullptr;
    if (eval == nullptr || !lookupGraphicsPrivateFunction(eval, functionName, funcDef)) {
        return value;
    }
    ArrayOfVector inputs;
    inputs << value;
    inputs << ArrayOf::graphicsObject(
        findGraphicsObjectHandle(typing.axis), typing.axis->getClassName());
    inputs << ArrayOf::characterArray(typing.axisName);
    inputs << ArrayOf::characterArray(typing.width ? typing.kind + L"Width" : typing.kind);
    inputs << ArrayOf::logicalScalar(typing.limits);
    inputs << ArrayOf::logicalScalar(typing.ticks);
    ArrayOfVector result = funcDef->evaluateFunction(eval, inputs, 1);
    return result.empty() ? value : result[0];
}
//=============================================================================
static bool
sameNumbers(const ArrayOf& a, const ArrayOf& b)
{
    if (a.elementCount() != b.elementCount()) {
        return false;
    }
    ArrayOf da(a);
    ArrayOf db(b);
    da.promoteType(NLS_DOUBLE);
    db.promoteType(NLS_DOUBLE);
    const auto* pa = static_cast<const double*>(da.dataPointer());
    const auto* pb = static_cast<const double*>(db.dataPointer());
    for (indexType k = 0; k < da.elementCount(); ++k) {
        if (!(pa[k] == pb[k] || (std::isnan(pa[k]) && std::isnan(pb[k])))) {
            return false;
        }
    }
    return true;
}
//=============================================================================
// The values of deleted objects are dropped each time the store has doubled.
static void
rememberValue(const std::pair<int64, std::wstring>& key, const GivenValue& entry)
{
    static size_t sweepSize = 256;
    givenValues[key] = entry;
    if (givenValues.size() < sweepSize) {
        return;
    }
    for (auto it = givenValues.begin(); it != givenValues.end();) {
        if (isDeletedGraphicsObject(it->first.first)
            || findGraphicsObject(it->first.first, false) == nullptr) {
            it = givenValues.erase(it);
        } else {
            ++it;
        }
    }
    sweepSize = std::max<size_t>(256, 2 * givenValues.size());
}
//=============================================================================
// What a converted value depends on: the kind of the ruler, the unit and format of a
// duration ruler, the data and tick label formats of the limits and ticks of a datetime
// ruler, or the categories of a categorical one.
static std::wstring
conversionSignature(const RulerTyping& typing)
{
    std::wstring signature = typing.kind + (typing.width ? L"Width" : L"");
    if (typing.kind == L"duration") {
        signature += L"|" + typing.axis->findStringProperty(typing.axisName + L"AxisDurationUnit");
        signature += L"|" + typing.axis->findStringProperty(typing.axisName + L"TickLabelFormat");
    } else if (typing.kind == L"datetime") {
        signature
            += L"|" + typing.axis->findStringProperty(typing.axisName + L"AxisDatetimeFormat");
    }
    if (typing.kind == L"datetime" && typing.limits) {
        signature += typing.ticks ? L"|ticks" : L"|limits";
        signature += L"|" + typing.axis->findStringProperty(typing.axisName + L"TickLabelFormat");
        signature += L"|"
            + typing.axis->findStringProperty(typing.axisName + L"TickLabelAutoFormat_Hidden");
    } else if (typing.kind == L"categorical") {
        auto* ticks = dynamic_cast<GOCategoricalVectorProperty*>(
            typing.axis->findProperty(typing.axisName + L"Tick", false));
        if (ticks != nullptr) {
            for (const std::wstring& name : ticks->categoryNames()) {
                signature += L"|" + name;
            }
        }
    }
    return signature;
}
//=============================================================================
static GOAxis*
firstChildAxes(GraphicsObject* fp)
{
    auto* children
        = dynamic_cast<GOGObjectsProperty*>(fp->findProperty(GO_CHILDREN_PROPERTY_NAME_STR, false));
    if (children == nullptr) {
        return nullptr;
    }
    for (int64 handle : children->data()) {
        if (handle < HANDLE_OFFSET_OBJECT || isDeletedGraphicsObject(handle)) {
            continue;
        }
        if (auto* axis = dynamic_cast<GOAxis*>(findGraphicsObject(handle, false))) {
            return axis;
        }
    }
    return nullptr;
}
//=============================================================================
} // namespace Nelson::GraphicsGateway
//=============================================================================
